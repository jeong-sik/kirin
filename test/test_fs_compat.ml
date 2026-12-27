(** Fs_compat, without an event loop and in one. *)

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
  let save name () = done_ (fun () -> Fs_compat.save (path name) "") in
  Fs_compat.mkdir_p (path "dir");
  fails (load "missing") "missing" "No such file or directory";
  fails (load "file/below") "file/below" "Not a directory";
  fails (load "dir") "dir" "Is a directory";
  fails
    (fun () -> String.concat " " (Fs_compat.readdir (path "missing")))
    "missing" "No such file or directory";
  fails (fun () -> done_ (fun () -> Fs_compat.mkdir_p (path "file"))) "file" "File exists";
  fails (save "file/below/x") "file" "File exists";
  fails (save "dir") "dir" "Is a directory"

(* Its entry says that it has no bytes. Only Linux has it. *)
let test_file_without_a_size () =
  let status = "/proc/self/status" in
  if Sys.file_exists status then
    check bool "all that is there" false (String.equal "" (Fs_compat.load status))

(* -- What becomes of the old file ------------------------------------------------ *)

let test_permissions () =
  in_directory @@ fun path ->
  let stats () = Unix.stat (path "file") in
  Fs_compat.save (path "file") "old";
  let is_kept permissions =
    Unix.chmod (path "file") permissions;
    Fs_compat.save (path "file") "new";
    check int (Printf.sprintf "%o" permissions) permissions (stats ()).st_perm
  in
  is_kept 0o600;
  (* The umask of a program usually does not allow this one. *)
  is_kept 0o666;
  let is_other group = group <> (stats ()).st_gid in
  Option.iter
    (fun group ->
      Unix.chown (path "file") (Unix.geteuid ()) group;
      Fs_compat.save (path "file") "new";
      check int "group" group (stats ()).st_gid)
    (List.find_opt is_other (Array.to_list (Unix.getgroups ())))

let test_links () =
  in_directory @@ fun path ->
  Fs_compat.save (path "real/file") "old";
  Unix.link (path "real/file") (path "hard link");
  Unix.symlink "real/file" (path "link");
  Unix.symlink "link" (path "link to it");
  Unix.symlink "real/later" (path "to nothing");
  Fs_compat.save (path "link to it") "new";
  Fs_compat.save (path "to nothing") "later";
  contains "where the link leads to" "new" (path "real/file");
  contains "a file that was not there" "later" (path "real/later");
  check (list string) "the links are links"
    [ "real/file"; "link"; "real/later" ]
    (List.map (fun name -> Unix.readlink (path name)) [ "link"; "link to it"; "to nothing" ]);
  contains "it is another file now" "old" (path "hard link")

(* A channel reads 64 KiB at a time, so most of the text is read after the save. *)
let test_open_file () =
  in_directory @@ fun path ->
  let old_text = String.make 1_000_000 'a' in
  Fs_compat.save (path "file") old_text;
  let read =
    In_channel.with_open_bin (path "file") @@ fun file ->
    let beginning = Option.get (In_channel.really_input_string file 1) in
    Fs_compat.save (path "file") "new";
    beginning ^ In_channel.input_all file
  in
  check bool "the old text to its end" true (String.equal old_text read);
  contains "whoever opens it later" "new" (path "file")

let test_failed_save () =
  in_directory @@ fun path ->
  Fs_compat.save (path "dir/file") "old";
  let fails name =
    match Fs_compat.save (path name) "new" with
    | () -> failf "%s: saved" name
    | exception Sys_error reason -> reason
  in
  (* Only a directory can have this name, and only the last step finds that out. *)
  ignore (fails "dir/new/" : string);
  check (list string) "nothing is left behind" [ "file" ] (Fs_compat.readdir (path "dir"));
  if not Temp_files.is_root then begin
    Unix.chmod (path "dir/file") 0o444;
    check string "a file that nobody may change" (path "dir/file: Permission denied")
      (fails "dir/file");
    Unix.chmod (path "dir/file") 0o644;
    Unix.chmod (path "dir") 0o500;
    Fun.protect ~finally:(fun () -> Unix.chmod (path "dir") 0o700) @@ fun () ->
    check string "a directory that nobody may change" (path "dir: Permission denied")
      (fails "dir/file")
  end;
  contains "the old text is there" "old" (path "dir/file")

let test_devices () =
  Fs_compat.save "/dev/null" "a";
  check bool "it is still one" true ((Unix.stat "/dev/null").st_kind = S_CHR)

(* Linux has a file for this. *)
let test_full_device () =
  let full = "/dev/full" in
  if Sys.file_exists full then
    check_raises "nothing is lost silently"
      (Sys_error (full ^ ": No space left on device"))
      (fun () -> Fs_compat.save full "a")

(* -- On a full disk ------------------------------------------------------------------ *)

(* With the argument "save" and a path, the test program does this and nothing else. A channel
   keeps so short a text until it is closed, which is where an error is easily lost. *)
let save_and_say path =
  let text = String.make 20_000 'b' in
  let say ~append =
    print_endline
      (match Fs_compat.save ~append path text with
       | () -> "saved"
       | exception Sys_error reason -> reason)
  in
  say ~append:false;
  say ~append:true;
  (* Without what a program does at its end: whoever measures the coverage writes a file there. *)
  Unix._exit 0

(* A program that can write nothing into a file, as if the disk was full. *)
let test_full_disk () =
  in_directory @@ fun path ->
  Fs_compat.save (path "file") "old";
  let program =
    Unix.open_process_args_in "/bin/sh"
      [|
        "sh"; "-c"; {|trap '' XFSZ; ulimit -f 0; exec "$0" save "$1"|}; Sys.executable_name;
        path "file";
      |]
  in
  let said = In_channel.input_all program in
  ignore (Unix.close_process_in program : Unix.process_status);
  let no_room = path "file: File too large\n" in
  check string "it says so, both times" (no_room ^ no_room) said;
  contains "the old text is there" "old" (path "file");
  check (list string) "nothing is left behind" [ "file" ] (Fs_compat.readdir (path ""))

(* -- While other requests go on ---------------------------------------------------- *)

(* Whether another fiber gets its turn before [f] has ended. *)
let lets_others_go_on f =
  let has_ended = ref false and others = ref false in
  Eio.Fiber.both (fun () -> f (); has_ended := true) (fun () -> others := not !has_ended);
  !others

let test_others_go_on () =
  in_directory @@ fun path ->
  Fs_compat.save (path "file") "";
  List.iter
    (fun (name, f) -> check bool name true (lets_others_go_on f))
    [
      "load", (fun () -> ignore (Fs_compat.load (path "file") : string));
      "save", (fun () -> Fs_compat.save (path "file") "a");
      "mkdir_p", (fun () -> Fs_compat.mkdir_p (path "a/b"));
      "readdir", (fun () -> ignore (Fs_compat.readdir (path "") : string list));
      "file_exists", (fun () -> ignore (Fs_compat.file_exists (path "file") : bool));
      "is_directory", (fun () -> ignore (Fs_compat.is_directory (path "") : bool));
    ]

(* A pipe is like a disk that does not answer: whoever reads it waits until somebody else has
   written. If nobody can, the alarm ends the program. *)
let with_a_pipe f =
  in_directory @@ fun path ->
  Unix.mkfifo (path "pipe") 0o600;
  ignore (Unix.alarm 60 : int);
  Fun.protect ~finally:(fun () -> ignore (Unix.alarm 0 : int)) (fun () -> f (path "pipe"))

let test_slow_disk () =
  with_a_pipe @@ fun pipe ->
  let text = ref "" in
  Eio.Fiber.both
    (fun () -> text := Fs_compat.load pipe)
    (fun () -> Fs_compat.save pipe "written later");
  check string "what the other fiber has written" "written later" !text

let test_cancelled_load () =
  with_a_pipe @@ fun pipe ->
  let text = ref "" in
  let load context =
    Eio.Fiber.both
      (fun () -> text := Fs_compat.load pipe)
      (fun () ->
        Eio.Cancel.cancel context Exit;
        (* Not [Fs_compat]: this fiber is cancelled too, and gets no thread any more. *)
        Out_channel.with_open_bin pipe (fun channel ->
          Out_channel.output_string channel "written later"))
  in
  (match Eio.Cancel.sub load with
   | () -> ()
   | exception Eio.Cancel.Cancelled Exit -> ());
  check string "the request has waited for it" "written later" !text

let old_text = String.make 1_000_000 'a'
let new_text = String.make 1_000_000 'b'

let has_new_text what path =
  check bool what true (String.equal new_text (Fs_compat.load path))

(* Both texts have the same length. To read one takes about as long as to save it, but to ask
   for the length does not, so this sees what is there in between. *)
let test_read_while_it_is_saved () =
  in_directory @@ fun path ->
  Fs_compat.save (path "file") old_text;
  let is_saved = ref false in
  Eio.Fiber.both
    (fun () ->
      Fs_compat.save (path "file") new_text;
      is_saved := true)
    (fun () ->
      while not !is_saved do
        let length = (Unix.stat (path "file")).st_size in
        if length <> String.length old_text then failf "only %d bytes are there" length;
        Eio.Fiber.yield ()
      done);
  has_new_text "afterwards" (path "file")

(* The client leaves as soon as the save has begun. *)
let test_cancelled_save () =
  in_directory @@ fun path ->
  Fs_compat.save (path "file") old_text;
  let is_saved = ref false in
  let has_begun () =
    Array.length (Sys.readdir (path "")) > 1
    || (Unix.stat (path "file")).st_size <> String.length old_text
  in
  Eio.Fiber.first
    (fun () ->
      Fs_compat.save (path "file") new_text;
      is_saved := true)
    (fun () -> while not (!is_saved || has_begun ()) do Eio.Fiber.yield () done);
  has_new_text "it goes on to its end" (path "file");
  check (list string) "nothing is left behind" [ "file" ] (Fs_compat.readdir (path ""))

(* As in [Fun.protect ~finally], when the client has left. *)
let test_after_a_cancellation () =
  in_directory @@ fun path ->
  let save name = Fs_compat.save (path name) "a" in
  Eio.Cancel.sub (fun context ->
    Eio.Cancel.cancel context Exit;
    check_raises "nothing begins any more" (Eio.Cancel.Cancelled Exit) (fun () -> save "too late");
    Eio.Cancel.protect (fun () -> save "protected"));
  check (list string) "what is there" [ "protected" ] (Fs_compat.readdir (path ""))

(* -- While a disk hangs -------------------------------------------------------------- *)

let with_a_file f =
  in_directory @@ fun path ->
  Fs_compat.save (path "file") "content";
  f (fun () -> Fs_compat.load (path "file"))

(* The event loop of [Eio_mock] has no threads. *)
let test_mock_loop () =
  with_a_file @@ fun load ->
  check string "it just reads" "content" (Eio_mock.Backend.run load)

(* As many calls have a thread as ever, and no more. *)
let check_places load =
  Hanging_disk.while_it_hangs @@ fun _ ->
  check bool "one more waits in line" true (Hanging_disk.waits_in_line load)

let test_line () =
  with_a_file @@ fun load ->
  Hanging_disk.while_it_hangs (fun answer ->
    check bool "there is no thread for one more" true (Hanging_disk.waits_in_line load);
    let in_turn _ () = check string "one after the other gets one" "content" (load ()) in
    Eio.Fiber.both (fun () -> Eio.Fiber.all (List.init 100 in_turn)) answer);
  check_places load

let test_places_come_back () =
  with_a_file @@ fun load ->
  for _ = 1 to Hanging_disk.places do
    match Fs_compat.load "/there/is/no/such/file" with
    | (_ : string) -> fail "there is one"
    | exception Sys_error _ -> ()
  done;
  check_places load;
  Hanging_disk.while_it_hangs (fun _ ->
    for _ = 1 to Hanging_disk.places do
      check bool "it leaves the line" true (Hanging_disk.waits_in_line load)
    done);
  check_places load

(* The client has left, but the thread of its request still waits for the disk. *)
let test_cancelled_while_it_hangs () =
  with_a_file @@ fun load ->
  in_directory @@ fun path ->
  Unix.mkfifo (path "pipe") 0o600;
  let leave context () =
    let other_end = Hanging_disk.other_end (path "pipe") in
    Fun.protect ~finally:(fun () -> Unix.close other_end) @@ fun () ->
    Eio.Cancel.cancel context Exit;
    Eio.Cancel.protect (fun () ->
      check bool "nobody gets its place" true (Hanging_disk.waits_in_line load))
  in
  Hanging_disk.while_it_hangs (fun answer ->
    answer ();
    match
      Eio.Cancel.sub (fun context ->
        Eio.Fiber.both (fun () -> ignore (Fs_compat.load (path "pipe") : string)) (leave context))
    with
    | () -> ()
    | exception Eio.Cancel.Cancelled Exit -> ());
  check_places load

let test_another_domain () =
  Eio_main.run @@ fun env ->
  let elsewhere f = Eio.Domain_manager.run (Eio.Stdenv.domain_mgr env) f in
  with_a_file @@ fun load ->
  Hanging_disk.while_it_hangs (fun answer ->
    check bool "there is no thread there either" true
      (elsewhere (fun () -> Hanging_disk.waits_in_line load));
    let in_line, is_in_line = Eio.Promise.create () in
    let text = ref "" in
    Eio.Fiber.both
      (fun () ->
        elsewhere (fun () ->
          Eio.Fiber.both (fun () -> text := load ()) (Eio.Promise.resolve is_in_line)))
      (fun () ->
        Eio.Promise.await in_line;
        answer ());
    check string "until a call of this one has ended" "content" !text);
  check_places load

(* Nobody can wait in line there. *)
let test_another_domain_without_an_event_loop () =
  with_a_file @@ fun load ->
  Hanging_disk.while_it_hangs (fun _ ->
    check string "it just reads" "content" (Domain.join (Domain.spawn load)));
  check_places load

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
    "a file without a size", test_file_without_a_size;
    "permissions stay", test_permissions;
    "links", test_links;
    "a file that somebody has open", test_open_file;
    "a save that fails", test_failed_save;
    "devices", test_devices;
    "a full device", test_full_device;
  ]

let with_other_requests =
  [
    "they go on", test_others_go_on;
    "a disk that is slow", test_slow_disk;
    "a request ends while it loads", test_cancelled_load;
    "a file is read while it is saved", test_read_while_it_is_saved;
    "a request ends while it saves", test_cancelled_save;
    "a request has ended before", test_after_a_cancellation;
  ]

let while_a_disk_hangs =
  [
    "the next calls wait in line", test_line;
    "places come back", test_places_come_back;
    "a request ends while its call hangs", test_cancelled_while_it_hangs;
    "a domain without an event loop", test_another_domain_without_an_event_loop;
  ]

let () =
  let group = List.map (fun (name, test) -> test_case name `Quick test) in
  let in_an_event_loop (name, test) = name, fun () -> Eio_main.run (fun _ -> test ()) in
  match Sys.argv with
  | [| _; "save"; path |] -> save_and_say path
  | _ ->
    run "Fs_compat"
      [
        "without an event loop", group (cases @ [ "a full disk", test_full_disk ]);
        "in an event loop", group (List.map in_an_event_loop (cases @ with_other_requests));
        "in the event loop of a test", group [ "load", test_mock_loop ];
        ( "while a disk hangs",
          group
            (List.map in_an_event_loop while_a_disk_hangs
             @ [ "another domain", test_another_domain ]) );
      ]
