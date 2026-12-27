module Html = Kirin.Html
module Swap = Swap
module Request = Request
module Response = Response

let hx name = Html.attribute ("hx-" ^ name)

(* htmx runs a text that begins with [js:] as a program. This begins with a brace. *)
let json_object fields = Yojson.Safe.to_string (`Assoc fields)

(* {1 A page and its parts} *)

let respond = Page.respond
let redirect = Page.redirect
let only_html = Page.only_html

(* The rules of htmx 2, and one more: https://htmx.org/docs/#response-handling *)
let response_handling : Yojson.Safe.t =
  let answer code ~swap others =
    `Assoc ([ ("code", `String code); ("swap", `Bool swap) ] @ others)
  in
  `List
    [ answer "204" ~swap:false [];
      answer "[23].." ~swap:true [];
      answer "422" ~swap:true [];
      answer "[45].." ~swap:false [ ("error", `Bool true) ] ]

let config ?(settings = []) () =
  let usual =
    [ ("responseHandling", response_handling);
      ("allowNestedOobSwaps", `Bool false);
      ("refreshOnHistoryMiss", `Bool true) ]
  in
  let others = List.filter (fun (name, _) -> not (List.mem_assoc name settings)) usual in
  Html.(meta [ a_name "htmx-config"; a_content (json_object (others @ settings)) ])

(* {1 Requests} *)

let get = hx "get"
let post = hx "post"
let put = hx "put"
let patch = hx "patch"
let delete = hx "delete"
let trigger = hx "trigger"
let boost on = hx "boost" (string_of_bool on)
let include_ = hx "include"
let vals fields = hx "vals" (json_object fields)

let headers fields =
  hx "headers" (json_object (List.map (fun (name, value) -> (name, `String value)) fields))

let confirm = hx "confirm"
let prompt = hx "prompt"
let indicator = hx "indicator"
let disabled_elt = hx "disabled-elt"
let sync = hx "sync"

(* {1 Answers} *)

let target = hx "target"
let swap ?modifiers style = hx "swap" (Swap.to_string ?modifiers style)
let select = hx "select"

let swap_oob ?target part =
  let style = Swap.to_string (part :> Swap.t) in
  hx "swap-oob" (match target with None -> style | Some selector -> style ^ ":" ^ selector)

let in_history name (which : [ `Requested | `Unchanged | `Address of string ]) =
  hx name
    (match which with `Requested -> "true" | `Unchanged -> "false" | `Address address -> address)

let push_url = in_history "push-url"
let replace_url = in_history "replace-url"
let preserve = hx "preserve" "true"

(* {1 Scripts} *)

let on event program =
  if String.exists (function 'A' .. 'Z' -> true | _ -> false) event then
    invalid_arg (Printf.sprintf "Kirin_htmx.on: the capital letters of %s would be lost" event);
  hx ("on:" ^ event) program
