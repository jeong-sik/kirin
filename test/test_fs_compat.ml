(** Fs_compat, without the file system of Eio and with it. *)

open Alcotest
module Fs_compat = Kirin.Fs_compat

let rec remove path =
  if Sys.is_directory path then begin
    Array.iter (fun name -> remove (Filename.concat path name)) (Sys.readdir path);
    Sys.rmdir path
  end
  else Sys.remove path

let in_directory f =
  let directory = Filename.temp_dir "kirin_fs_compat" "" in
  Fun.protect ~finally:(fun () -> remove directory) (fun () -> f (Filename.concat directory))

let contains message expected path = check string message expected (Fs_compat.load path)

let test_save_creates_parent_dirs () =
  in_directory @@ fun path ->
  Fs_compat.save (path "a/b/c.txt") "hello";
  check bool "file exists" true (Sys.file_exists (path "a/b/c.txt"));
  contains "content" "hello" (path "a/b/c.txt")

let test_save_replaces () =
  in_directory @@ fun path ->
  Fs_compat.save (path "file") "a long text";
  Fs_compat.save (path "file") "short";
  contains "nothing of the first text is left" "short" (path "file")

let test_save_appends () =
  in_directory @@ fun path ->
  Fs_compat.save (path "log") "one\n";
  Fs_compat.save ~append:true (path "log") "two\n";
  Fs_compat.save ~append:true (path "log") "three\n";
  contains "every text is there" "one\ntwo\nthree\n" (path "log")

let test_append_creates () =
  in_directory @@ fun path ->
  Fs_compat.save ~append:true (path "logs/today") "one\n";
  contains "the file is new" "one\n" (path "logs/today")

let cases =
  [
    "save creates parent dirs", test_save_creates_parent_dirs;
    "save replaces the content", test_save_replaces;
    "save appends", test_save_appends;
    "append creates the file", test_append_creates;
  ]

(* [set_fs] is for the rest of the program, so these run first. *)
let without_eio test () =
  check bool "no file system is set" true (Option.is_none (Fs_compat.get_fs ()));
  test ()

let with_eio test () =
  Eio_main.run @@ fun env ->
  Fs_compat.set_fs (Eio.Stdenv.fs env);
  test ()

let () =
  let group wrap = List.map (fun (name, test) -> test_case name `Quick (wrap test)) cases in
  run "Fs_compat" [ "blocking", group without_eio; "Eio", group with_eio ]
