(** Bodies that are sent while they are made, and files that clients send.

    Run with: dune exec examples/streaming/main.exe

    {v
curl -N http://localhost:8000/steps              one line after the other
curl -OJ http://localhost:8000/squares           100,000 rows as a download
curl -T photo.jpg http://localhost:8000/uploads  keeps a file, and prints its URL
    v} *)

open Kirin

(* -- Bodies ----------------------------------------------------------------- *)

let steps clock _req =
  stream ~headers:[ "Content-Type", "text/plain; charset=utf-8" ] (fun send ->
    for step = 1 to 10 do
      send (Printf.sprintf "step %d of 10\n" step);
      Eio.Time.sleep clock 0.5
    done)

(* [send] waits until the client has taken the rows, so there are never more than
   1,000 of them in memory. *)
let squares _req =
  let row i = Printf.sprintf "%d,%d\n" i (i * i) in
  stream ~headers:[ "Content-Type", "text/csv; charset=utf-8" ] (fun send ->
    send "number,square\n";
    for thousand = 0 to 99 do
      send (String.concat "" (List.init 1000 (fun i -> row ((1000 * thousand) + i))))
    done)
  |> attachment "제곱수.csv"

(* -- Files -------------------------------------------------------------------- *)

let max_upload = 100 * 1024 * 1024

(* The body goes to the disk while it arrives. The name comes from this program:
   one from the client could be the name of another file, or lead out of [dir]. *)
let save_body fs dir req =
  Request.set_body_limit max_upload req;
  let path = Filename.temp_file ~temp_dir:dir "upload-" "" in
  match
    Eio.Path.with_open_out ~create:(`Or_truncate 0o600)
      Eio.Path.(fs / path)
      (fun file -> Eio.Flow.copy (Request.body_source req) file)
  with
  | () -> Filename.basename path
  | exception error ->
    (* The client has gone, or it sends too much. *)
    let backtrace = Printexc.get_raw_backtrace () in
    Sys.remove path;
    Printexc.raise_with_backtrace error backtrace

let upload fs dir uploads req =
  text ~status:`Created (Static.url uploads (save_body fs dir req) ^ "\n")

(* As an attachment, because a page among the uploads could run its scripts as a
   page of this site. *)
let download uploads req =
  Static.middleware uploads (fun _ -> not_found ()) req |> attachment "upload"

let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let dir = Filename.temp_dir "kirin-uploads" "" in
  let uploads = Static.live ~at:"/uploads" dir in
  Printf.printf "http://localhost:8000 keeps uploads in %s\n%!" dir;
  run ~sw ~env
  @@ logger
  @@ router
       [
         get "/steps" (steps (Eio.Stdenv.clock env));
         get "/squares" squares;
         put "/uploads" (upload (Eio.Stdenv.fs env) dir uploads);
         get "/uploads/:name" (download uploads);
       ]
