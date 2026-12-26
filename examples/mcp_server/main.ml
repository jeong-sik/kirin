(* Notes that a language model can find, read and add to.

   At http://localhost:8080/mcp:
     dune exec examples/mcp_server/main.exe
   As a program that its client starts:
     dune exec examples/mcp_server/main.exe -- --stdio
   To look at it in a browser:
     npx @modelcontextprotocol/inspector *)

open Kirin
module Mcp = Kirin_mcp

type note = { id : int; title : string; text : string }

(* In a server with several domains, two calls can add a note at the same time. *)
let notes = Atomic.make [ { id = 1; title = "Kirin"; text = "A kirin has one horn" } ]

let rec add title text =
  let before = Atomic.get notes in
  let note = { id = List.length before + 1; title; text } in
  if Atomic.compare_and_set notes before (before @ [ note ]) then note else add title text

let words note = String.split_on_char ' ' (String.lowercase_ascii (note.title ^ " " ^ note.text))
let link note = Mcp.link ~name:note.title (Printf.sprintf "notes://%d" note.id)

let find =
  Mcp.tool "find_notes" ~description:"Finds the notes with a word in them" ~read_only:true
    Schema.(field "word" (string ~min_length:1 ()) ~description:"One word, in any case")
    (fun _ word ->
      let has_it note = List.mem (String.lowercase_ascii word) (words note) in
      match List.filter has_it (Atomic.get notes) with
      | [] -> Error ("There is no note with the word " ^ word)
      | found -> Ok (List.map link found))

let save =
  Mcp.tool "add_note" ~description:"Adds a note" ~destructive:false
    Schema.(
      let+ title = field "title" (string ~min_length:1 ~max_length:100 ())
      and+ text = field "text" (string ~max_length:10_000 ()) in
      (title, text))
    (fun _ (title, text) -> Ok [ link (add title text) ])

let count =
  Mcp.structured_tool "count_words" ~description:"Counts the words of all notes" ~read_only:true
    ~output:Schema.(field "words" (int ()))
    Schema.(return ())
    (fun call () ->
      let notes = Atomic.get notes in
      let total = float_of_int (List.length notes) in
      let count i note =
        Mcp.progress call ~total ~message:note.title (float_of_int i);
        List.length (words note)
      in
      let words = List.fold_left ( + ) 0 (List.mapi count notes) in
      Ok (`Assoc [ ("words", `Int words) ]))

let note =
  Mcp.template ~name:"note" "notes://{id}" ~description:"One note" ~mime:"text/plain"
    Schema.(field "id" (int ()))
    (fun _ id ->
      List.find_opt (fun note -> note.id = id) (Atomic.get notes)
      |> Option.map (fun note -> Mcp.document (note.title ^ "\n\n" ^ note.text)))

let summary =
  Mcp.prompt "summary" ~description:"Sums up all notes"
    Schema.(field "length" (enum [ ("short", "one sentence"); ("long", "one page") ]))
    (fun _ length ->
      let texts = List.map (fun note -> note.title ^ ": " ^ note.text) (Atomic.get notes) in
      Ok [ Mcp.user (Mcp.text ("Sum this up in " ^ length ^ ".\n\n" ^ String.concat "\n" texts)) ])

let server =
  Mcp.server ~name:"notes" ~version:"1.0.0" ~instructions:"The notes of the person who asks you."
    [ find; save; count; note; summary ]

let over_http () =
  print_endline "http://localhost:8080/mcp";
  start ~port:8080 (logger (router (Mcp.routes server ~access:Mcp.anyone)))

let over_stdio () =
  Eio_main.run (fun env ->
    Mcp.stdio server ~principal:() ~stdin:(Eio.Stdenv.stdin env) ~stdout:(Eio.Stdenv.stdout env))

let () = if Array.mem "--stdio" Sys.argv then over_stdio () else over_http ()
