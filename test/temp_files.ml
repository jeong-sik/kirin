(* Files in a directory that is there for one test. *)

let rec remove path =
  match (Unix.lstat path).st_kind with
  | S_DIR ->
    Array.iter (fun name -> remove (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path
  | S_REG | S_CHR | S_BLK | S_LNK | S_FIFO | S_SOCK -> Unix.unlink path

let write path content =
  Kirin.Fs_compat.mkdir_p (Filename.dirname path);
  Out_channel.with_open_bin path (fun channel -> Out_channel.output_string channel content)

(* As a deployment does it: whoever has the old file open keeps it. *)
let replace path content =
  write (path ^ ".new") content;
  Unix.rename (path ^ ".new") path

(* [with_files files f] is [f dir], for a [dir] with these names and contents. *)
let with_files files f =
  let dir = Filename.temp_dir "kirin" "" in
  Fun.protect ~finally:(fun () -> remove dir) @@ fun () ->
  List.iter (fun (name, content) -> write (Filename.concat dir name) content) files;
  f dir

(* Nothing is forbidden to root. *)
let is_root = Unix.geteuid () = 0

(* What a client has got when the body of [response] fails. *)
let sent_before_failure response =
  match Kirin.Response.body response with
  | String _ | Upgrade _ -> Alcotest.fail "the body is not read while it is sent"
  | Stream { write; length = _ } -> (
      let sent = Buffer.create 100 in
      let stopping, _ = Eio.Promise.create () in
      match write { send = Buffer.add_string sent; stopping; timers = None } with
      | () -> Alcotest.failf "the body did not fail, but sent %S" (Buffer.contents sent)
      | exception _ -> Buffer.contents sent)
