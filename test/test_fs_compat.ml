(** Fs_compat, without the file system of Eio and with it. *)

open Alcotest
module Fs_compat = Kirin.Fs_compat

let in_directory f = Temp_files.with_files [] (fun dir -> f (Filename.concat dir))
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

let test_load_bytes () =
  in_directory @@ fun path ->
  let content = String.init 100_000 (fun i -> Char.chr (i mod 256)) in
  Fs_compat.save (path "file") content;
  check bool "load" true (String.equal content (Fs_compat.load (path "file")));
  check bool "load_binary" true (String.equal content (Fs_compat.load_binary (path "file")))

let test_what_is_there () =
  in_directory @@ fun path ->
  Fs_compat.save (path "dir/file") "";
  Unix.symlink "missing" (path "link");
  let is name ~there ~directory =
    check bool (name ^ " exists") there (Fs_compat.file_exists (path name));
    check bool (name ^ " is a directory") directory (Fs_compat.is_directory (path name))
  in
  is "dir" ~there:true ~directory:true;
  is "dir/file" ~there:true ~directory:false;
  is "missing" ~there:false ~directory:false;
  is "dir/file/below" ~there:false ~directory:false;
  is "link" ~there:false ~directory:false

let test_forbidden_directory () =
  in_directory @@ fun path ->
  Fs_compat.save (path "dir/file") "";
  Unix.chmod (path "dir") 0o000;
  Fun.protect ~finally:(fun () -> Unix.chmod (path "dir") 0o700) @@ fun () ->
  if not Temp_files.is_root then begin
    check bool "as if it were not there" false (Fs_compat.file_exists (path "dir/file"));
    check_raises "why"
      (Sys_error (path "dir/file" ^ ": Permission denied"))
      (fun () -> ignore (Fs_compat.load (path "dir/file")))
  end

let test_readdir () =
  in_directory @@ fun path ->
  List.iter (fun name -> Fs_compat.save (path name) "") [ "b"; "c/d"; "a"; ".hidden" ];
  check (list string) "sorted" [ ".hidden"; "a"; "b"; "c" ] (Fs_compat.readdir (path ""))

(* One kind of exception, whichever way the program takes: a caller that expects
   a missing file does not have to know in which one it runs. *)
let test_errors () =
  in_directory @@ fun path ->
  Fs_compat.save (path "file") "";
  let fails f at reason =
    match f () with
    | (_ : string) -> failf "%s: no error" at
    | exception Sys_error text -> check string reason (path at ^ ": " ^ reason) text
  in
  let load name () = Fs_compat.load (path name) in
  let done_ f = f (); "done" in
  Fs_compat.mkdir_p (path "dir");
  fails (load "missing") "missing" "No such file or directory";
  fails (load "file/below") "file/below" "Not a directory";
  fails (load "dir") "dir" "Is a directory";
  fails
    (fun () -> String.concat " " (Fs_compat.readdir (path "missing")))
    "missing" "No such file or directory";
  fails (fun () -> done_ (fun () -> Fs_compat.mkdir_p (path "file"))) "file" "File exists";
  fails
    (fun () -> done_ (fun () -> Fs_compat.save (path "file/below/x") ""))
    "file" "File exists"

(* Linux has a file for this. *)
let test_disk_full () =
  let full = "/dev/full" in
  if Sys.file_exists full then
    check_raises "nothing is lost silently"
      (Sys_error (full ^ ": No space left on device"))
      (fun () -> Fs_compat.save full "a")

let cases =
  [
    "save creates parent dirs", test_save_creates_parent_dirs;
    "save replaces the content", test_save_replaces;
    "save appends", test_save_appends;
    "append creates the file", test_append_creates;
    "load gives every byte", test_load_bytes;
    "what is there", test_what_is_there;
    "a directory that may not be searched", test_forbidden_directory;
    "readdir", test_readdir;
    "errors", test_errors;
    "a full disk", test_disk_full;
  ]

(* [set_fs] is for the rest of the program, so these run first. *)
let without_eio test () = test ()

let with_eio test () =
  Eio_main.run @@ fun env ->
  Fs_compat.set_fs (Eio.Stdenv.fs env);
  test ()

let () =
  let group wrap = List.map (fun (name, test) -> test_case name `Quick (wrap test)) cases in
  run "Fs_compat" [ "blocking", group without_eio; "Eio", group with_eio ]
