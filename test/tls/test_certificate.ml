module Certificate = Kirin_tls.Certificate

let loaded = function
  | Ok certificate -> certificate
  | Error error -> Alcotest.failf "%a" Certificate.pp_error error

(* What went wrong, and with which file. *)
let problem = function
  | Certificate.Unreadable { file; _ } -> "cannot read " ^ Filename.basename file
  | Invalid { file; _ } -> "cannot use " ^ Filename.basename file
  | Unusable _ -> "they do not belong together"
  | Unwritable { file; _ } -> "cannot write " ^ Filename.basename file
  | Ended _ -> "it has ended"

let result = function
  | Ok (_ : Certificate.t) -> "fine"
  | Error error -> problem error

let shown certificate =
  let chain, key = Certificate.current certificate in
  X509.Certificate.encode_pem_multiple chain, X509.Private_key.encode_pem key

let pem (chain, key) = X509.Certificate.encode_pem_multiple chain, X509.Private_key.encode_pem key

(* The key is not printed when a test fails. *)
let same = Alcotest.(check (testable (Fmt.using fst Fmt.string) ( = )))

(* Runs [fn] with a new directory, whose files are deleted afterwards. *)
let with_directory fn () =
  let directory = Filename.temp_dir "kirin-tls" "" in
  let rec delete path =
    if Sys.is_directory path then begin
      Array.iter (fun name -> delete (Filename.concat path name)) (Sys.readdir path);
      Sys.rmdir path
    end
    else Sys.remove path
  in
  Fun.protect ~finally:(fun () -> delete directory) (fun () -> fn directory)

let write file text =
  Out_channel.with_open_bin file (fun channel -> Out_channel.output_string channel text)

let write_pair directory pair =
  let chain, key = pem pair in
  write (Filename.concat directory "chain.pem") chain;
  write (Filename.concat directory "key.pem") key

let load directory =
  Certificate.load
    ~chain:(Filename.concat directory "chain.pem")
    ~key:(Filename.concat directory "key.pem")

(* A server that shows [certificate], and a client: did they agree? *)
let connect certificate ~wants ~trusts =
  Eio_mock.Backend.run @@ fun () ->
  let one, other = Pipe.create () in
  let server, client =
    Eio.Fiber.pair
      (fun () ->
        Kirin_tls.Flow.server
          (Credentials.server ~shows:(Certificate.current certificate) ())
          (Pipe.flow one))
      (fun () -> Kirin_tls.Flow.client (Credentials.client ~wants ~trusts ()) (Pipe.flow other))
  in
  Result.is_ok server && Result.is_ok client

(* From files *)

let files directory =
  let root = Credentials.authority "At the top" in
  let below = Credentials.authority "Below" ~above:root in
  let server, key = Credentials.server_for "example.com" ~by:below in
  let pair = [ server; below.itself ], key in
  write_pair directory pair;
  let certificate = loaded (load directory) in
  same "the files" (pem pair) (shown certificate);
  Alcotest.(check bool) "the end of the first certificate" true
    (Ptime.equal (snd (X509.Certificate.validity server)) (Certificate.valid_until certificate));
  Alcotest.(check bool) "clients that know only the one at the top" true
    (connect certificate ~wants:"example.com" ~trusts:[ root.itself ])

let files_with_problems directory =
  let file name = Filename.concat directory name in
  let check name expected = Alcotest.(check string) name expected (result (load directory)) in
  let server, key = Credentials.server_for "example.com" ~by:Credentials.trusted in
  check "nothing there" "cannot read chain.pem";
  write_pair directory ([ server ], key);
  check "a pair" "fine";
  Sys.remove (file "key.pem");
  check "no key" "cannot read key.pem";
  write (file "key.pem") "a poem";
  check "something else instead of the key" "cannot use key.pem";
  write_pair directory ([ server ], key);
  write (file "chain.pem") (X509.Private_key.encode_pem key);
  check "a key instead of the certificate" "cannot use chain.pem";
  write_pair directory ([ server ], X509.Private_key.generate `P256);
  check "the key of another one" "they do not belong together";
  write_pair directory ([ Credentials.trusted.itself; server ], key);
  check "in the wrong order" "they do not belong together"

(* A clock that stands still, and tells when somebody sleeps. *)
module Clock = struct
  type t = {
    mutable time : float;
    asleep : unit Eio.Stream.t;
    wake : unit Eio.Stream.t;
  }

  type nonrec time = float

  let now t = t.time

  let sleep_until t time =
    Eio.Stream.add t.asleep ();
    Eio.Stream.take t.wake;
    t.time <- Float.max t.time time

  let create () =
    { time = Unix.gettimeofday (); asleep = Eio.Stream.create 1; wake = Eio.Stream.create 1 }

  let resource =
    let ops = Eio.Time.Pi.clock (module struct
      type nonrec t = t
      type nonrec time = time

      let now = now
      let sleep_until = sleep_until
    end)
    in
    fun t -> (Eio.Resource.T (t, ops) : float Eio.Time.clock_ty Eio.Resource.t)

  (* The sleeper wakes up, does what it has to do, and sleeps again. *)
  let once t = Eio.Stream.add t.wake (); Eio.Stream.take t.asleep
end

(* Runs [fn look] while [certificate] is watched. [look ()] are the problems of the
   next look. *)
let watched certificate fn =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let clock = Clock.create () and problems = ref [] in
  Eio.Fiber.fork_daemon ~sw (fun () ->
    Certificate.watch certificate ~clock:(Clock.resource clock)
      ~on_problem:(fun error -> problems := problem error :: !problems));
  Eio.Stream.take clock.asleep;
  fn clock (fun () -> problems := []; Clock.once clock; List.rev !problems)

let new_files directory =
  let pair () =
    let server, key = Credentials.server_for "example.com" ~by:Credentials.trusted in
    [ server ], key
  in
  let first = pair () and second = pair () and third = pair () in
  write_pair directory first;
  let certificate = loaded (load directory) in
  watched certificate @@ fun _ look ->
  let check name ?(problems = []) expected =
    Alcotest.(check (list string)) (name ^ ": problems") problems (look ());
    same name (pem expected) (shown certificate)
  in
  check "nothing has changed" first;
  write_pair directory second;
  check "new files" second;
  write (Filename.concat directory "chain.pem") (fst (pem third));
  check "only the certificate" ~problems:[ "they do not belong together" ] second;
  check "it is told once" second;
  write (Filename.concat directory "key.pem") (snd (pem third));
  check "and the key" third;
  Sys.remove (Filename.concat directory "key.pem");
  check "a file is gone" ~problems:[ "cannot read key.pem" ] third;
  check "it is told once, too" third;
  write_pair directory first;
  check "it is back" first

(* Made here *)

let made_for_names () =
  let certificate = loaded (Certificate.generate [ "localhost"; "127.0.0.1"; "::1" ]) in
  let authority = List.nth (fst (Certificate.current certificate)) 1 in
  let accepted wants = connect certificate ~wants ~trusts:[ authority ] in
  Alcotest.(check (list bool)) "its names, and another one" [ true; true; true; false; false ]
    (List.map accepted [ "localhost"; "127.0.0.1"; "::1"; "example.com"; "127.0.0.2" ]);
  Alcotest.(check bool) "nobody else vouches for it" false
    (connect certificate ~wants:"localhost" ~trusts:[ Credentials.trusted.itself ]);
  let days, _ =
    Ptime.Span.to_d_ps (Ptime.diff (Certificate.valid_until certificate) (Ptime_clock.now ()))
  in
  Alcotest.(check bool) "for a year" true (days = 364 || days = 365)

let names_that_are_none () =
  List.iter
    (fun names ->
      match Certificate.generate names with
      | Ok _ | Error _ -> Alcotest.fail "it has to be refused"
      | exception Invalid_argument _ -> ())
    [ []; [ "" ]; [ "." ]; [ "localhost"; "a b" ]; [ "https://example.com" ] ]

let later days = Option.get (Ptime.add_span (Ptime_clock.now ()) (Ptime.Span.v (days, 0L)))

let kept directory =
  let directory = Filename.concat directory "tls" in
  let make ?now ?(names = [ "localhost" ]) () =
    shown (loaded (Certificate.generate ?now ~directory names))
  in
  let file name = Filename.concat directory name in
  let first = make () in
  Alcotest.(check int) "only the owner reads the key" 0o600
    ((Unix.stat (file "kirin-key.pem")).st_perm land 0o777);
  same "after a restart" first (make ());
  same "for a long time" first (make ~now:(later 330) ());
  let authority = In_channel.with_open_bin (file "kirin-authority.pem") In_channel.input_all in
  Alcotest.(check bool) "what clients have to trust" true
    (connect
       (loaded (Certificate.generate ~directory [ "localhost" ]))
       ~wants:"localhost"
       ~trusts:(Credentials.get (X509.Certificate.decode_pem_multiple authority)));
  let check_new name before after =
    Alcotest.(check bool) name false (before = after);
    same (name ^ ", and kept") after (make ())
  in
  let second = make ~names:[ "localhost"; "127.0.0.1" ] () in
  check_new "one more name" first second;
  same "one name less" second (make ());
  write (file "kirin-certificate.pem") "";
  let third = make () in
  check_new "a file is empty" second third;
  Alcotest.(check bool) "the last thirty days" false (third = make ~now:(later 340) ())

let cannot_be_kept directory =
  let directory = Filename.concat directory "no such directory/tls" in
  Alcotest.(check string) "it is an error" "cannot write tls"
    (result (Certificate.generate ~directory [ "localhost" ]))

let after_days (clock : Clock.t) days = clock.time <- clock.time +. (float days *. 86_400.)

let made_again directory =
  let certificate = loaded (Certificate.generate ~directory [ "localhost" ]) in
  let first = shown certificate in
  watched certificate @@ fun clock look ->
  Alcotest.(check (list string)) "today" [] (look ());
  same "nothing happens" first (shown certificate);
  after_days clock 340;
  Alcotest.(check (list string)) "in 340 days" [] (look ());
  let second = shown certificate in
  Alcotest.(check bool) "there is another one" false (first = second);
  same "in the directory, too" second
    (shown (loaded (Certificate.generate ~now:(later 340) ~directory [ "localhost" ])));
  Alcotest.(check (list string)) "a minute later" [] (look ());
  same "it stays" second (shown certificate)

(* Clients could not learn of an authority that is not in the directory. *)
let kept_before_it_is_shown above =
  let directory = Filename.concat above "tls" in
  let certificate = loaded (Certificate.generate ~directory [ "localhost" ]) in
  let first = shown certificate in
  watched certificate @@ fun clock look ->
  Array.iter (fun name -> Sys.remove (Filename.concat directory name)) (Sys.readdir directory);
  Sys.rmdir directory;
  write directory "not a directory";
  after_days clock 340;
  Alcotest.(check (list string)) "it cannot be kept" [ "cannot write kirin-key.pem" ] (look ());
  Alcotest.(check (list string)) "it is told once" [] (look ());
  same "the old one goes on" first (shown certificate);
  Sys.remove directory;
  Alcotest.(check (list string)) "now it can" [] (look ());
  Alcotest.(check bool) "there is another one" false (first = shown certificate)

(* A program that renews the files of [load] makes them here. *)
let ended directory =
  let file name = Filename.concat directory name in
  let renew ~days =
    ignore (loaded (Certificate.generate ~now:(later days) ~directory [ "localhost" ]))
  in
  renew ~days:0;
  let certificate =
    loaded (Certificate.load ~chain:(file "kirin-certificate.pem") ~key:(file "kirin-key.pem"))
  in
  let first = shown certificate in
  let check name expected look = Alcotest.(check (list string)) name expected (look ()) in
  watched certificate @@ fun clock look ->
  after_days clock 364;
  check "on the last day" [] look;
  after_days clock 2;
  check "a day later" [ "it has ended" ] look;
  check "a minute later" [] look;
  same "there is no better one" first (shown certificate);
  renew ~days:366;
  check "it is renewed" [] look;
  Alcotest.(check bool) "there is another one" false (first = shown certificate);
  after_days clock 366;
  check "that one ends as well" [ "it has ended" ] look

let case name fn = Alcotest.test_case name `Quick fn

let tests =
  [
    ( "certificates from files",
      [
        case "two files" (with_directory files);
        case "files with problems" (with_directory files_with_problems);
        case "new files" (with_directory new_files);
        case "nobody renews it" (with_directory ended);
      ] );
    ( "certificates made here",
      [
        case "for names" made_for_names;
        case "names that are none" names_that_are_none;
        case "kept" (with_directory kept);
        case "cannot be kept" (with_directory cannot_be_kept);
        case "made again" (with_directory made_again);
        case "kept before it is shown" (with_directory kept_before_it_is_shown);
      ] );
  ]
