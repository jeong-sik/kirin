(* The id of a request: in the response, and in every line of the log that is written
   for it. *)

module C = Test_client
module S = Test_served
module T = Test_responses
module Logger = Kirin.Logger
module Request = Kirin.Request

let check = Alcotest.check
let last ?(headers = []) ?meth target = C.request ?meth ~headers:(C.close @ headers) target
let id_of response = T.header "x-request-id" response

let ids_of ?config ?peer handler wire =
  List.map
    (fun response ->
      match id_of response with
      | Some id -> id
      | None -> Alcotest.failf "status %d without an id" response.T.status)
    (S.responses ?config ?peer handler wire)

let is_random id =
  String.length id = 32
  && String.for_all (function '0' .. '9' | 'a' .. 'f' -> true | _ -> false) id

let check_random name ids =
  List.iter (fun id -> check Alcotest.bool (name ^ ": " ^ id) true (is_random id)) ids;
  check Alcotest.int (name ^ ": all are different") (List.length ids)
    (List.length (List.sort_uniq compare ids))

(* -- In the response -------------------------------------------------------- *)

let every_response () =
  let handler ~sleep req =
    match Request.path req with
    | "/raises" -> failwith "a defect"
    | "/slow" -> sleep 1000.; Kirin.text "late"
    | "/split" -> { (Kirin.text "a") with headers = Http.Header.of_list [ ("a", "b\r\nc: d") ] }
    | "/stream" -> Kirin.Response.stream (fun send -> send "a")
    | _ -> Kirin.text "ok"
  in
  let targets = [ "/"; "/"; "/raises"; "/slow"; "/split"; "/stream" ] in
  let wire = String.concat "" (List.map (fun target -> C.request target) targets) in
  let ids = ids_of handler (wire ^ C.request ~meth:"OPTIONS" "*" ^ last "/") in
  check Alcotest.int "how many" (List.length targets + 2) (List.length ids);
  check_random "one connection" ids;
  check_random "no request at all" (ids_of handler "nonsense\r\n\r\n");
  check_random "it does not go on" (ids_of handler "GET / HTTP/1.1\r\n")

(* Two different ones would help nobody. *)
let the_one_of_the_application () =
  let seen = ref "" in
  let handler ~sleep:_ req =
    seen := Request.id req;
    Kirin.text "ok" |> Kirin.with_header "X-Request-Id" "mine"
  in
  match S.responses handler (last "/") with
  | [ response ] ->
    check Alcotest.(list string) "only this one" [ !seen ]
      (List.filter_map
         (fun (name, value) -> if name = "x-request-id" then Some value else None)
         response.T.headers)
  | responses -> Alcotest.failf "%d responses" (List.length responses)

(* -- From a proxy ----------------------------------------------------------- *)

let proxy = "10.0.0.7"

(* What the server calls a request with these headers, and what the response says. *)
let taken ?id ?(from = proxy) headers =
  let inside = ref "" and outside = ref "" in
  let handler =
    Kirin.behind_proxies ?id [ "10.0.0.0/8" ] (fun req ->
      inside := Request.id req;
      Kirin.text "ok")
  in
  let handler ~sleep:_ req =
    let response = handler req in
    outside := Request.id req;
    response
  in
  let peer = `Tcp (Option.get (Kirin.Ip.parse from), 4000) in
  match ids_of ~peer handler (last ~headers "/") with
  | [ said ] ->
    check Alcotest.string "everywhere the same" said !inside;
    check Alcotest.string "also around the middleware" said !outside;
    said
  | ids -> Alcotest.failf "%d responses" (List.length ids)

let from_a_proxy () =
  let check_taken ?id name value =
    check Alcotest.string value value (taken ?id [ (name, value) ])
  in
  List.iter
    (check_taken "X-Request-Id")
    [ "a"; "f81d4fae-7dec-11d0-a765-00a0c91e6bf6"; "Root=1-67891233-abcdef;Self=1:2/3+4@5_6.7";
      String.make 128 'x' ];
  check_taken ~id:"X-Trace" "X-Trace" "another-field";
  let check_not_taken ?id ?from name headers = check_random name [ taken ?id ?from headers ] in
  List.iter
    (fun value -> check_not_taken (Printf.sprintf "%S" value) [ ("X-Request-Id", value) ])
    [ ""; "a b"; "a,b"; "a\"b"; "a\\b"; "<a>"; "a\tb"; "\xc3\xa9"; String.make 129 'x' ];
  check_not_taken "from anybody" ~from:"192.0.2.1" [ ("X-Request-Id", "a") ];
  check_not_taken "another field" ~id:"X-Trace" [ ("X-Request-Id", "a") ];
  check_not_taken "nothing" []

let the_wrong_id () =
  match Request.sent_by ~id:"a b" (Request.make `GET "/") with
  | exception Invalid_argument _ -> ()
  | (_ : Request.t) -> Alcotest.fail "accepted"

(* -- In the log ------------------------------------------------------------- *)

(* Also of a response that was cut. *)
let ids_in received =
  let prefix = "x-request-id: " in
  String.split_on_char '\n' received
  |> List.filter (String.starts_with ~prefix)
  |> List.map (fun line ->
       let start = String.length prefix in
       String.trim (String.sub line start (String.length line - start)))

(* [(message, id)] of what the server says while it answers [wire]. The id is the
   number of the response that has it. *)
let said handler wire =
  let ids = ref [] in
  let entries = S.entries_of (fun () -> ids := ids_in (S.exchange handler wire)) in
  let number id =
    match List.find_index (String.equal id) !ids with
    | Some number -> string_of_int number
    | None -> "unknown: " ^ id
  in
  List.map (fun { Logger.message; request_id; _ } -> (message, Option.map number request_id)) entries

let whoever_writes () =
  (* As deep in a view: nobody has passed it a request. *)
  let view () = Logger.info "view" in
  let handler ~sleep req =
    match Request.path req with
    | "/first" ->
      Request.background req (fun () -> sleep 10.; Logger.info "background");
      view ();
      Domain.join (Domain.spawn (fun () -> Logger.info "another domain"));
      Kirin.text "ok"
    | "/stream" ->
      Kirin.Response.stream (fun send ->
        send "a";
        Eio.Fiber.both (fun () -> sleep 100.; Logger.info "stream") (fun () -> Logger.info "fiber");
        failwith "it breaks")
    | _ -> failwith "a defect"
  in
  check
    Alcotest.(list (pair string (option string)))
    "each line has the id of its request"
    [
      ("view", Some "0"); ("another domain", None);
      ("Failed: GET /raises: Failure(\"a defect\")", Some "1"); ("fiber", Some "2");
      ("background", Some "0"); ("stream", Some "2");
      ("Response cut short: GET /stream: Failure(\"it breaks\")", Some "2");
    ]
    (said handler (C.request "/first" ^ C.request "/raises" ^ C.request "/stream"))

let requests_without_a_handler () =
  check
    Alcotest.(list (pair string (option string)))
    "malformed"
    [ ("Refused: a request that could not be read: malformed request line", Some "0") ]
    (said (fun ~sleep:_ _ -> Kirin.text "ok") "nonsense\r\n\r\n")

let outside_of_requests () =
  let entries = S.entries_of (fun () -> Logger.info "nobody asks") in
  check
    Alcotest.(list (option string))
    "no id" [ None ]
    (List.map (fun entry -> entry.Logger.request_id) entries)

let in_a_line () =
  let line format =
    let path = Filename.temp_file "kirin-request-id" ".log" in
    let id = ref "" in
    Out_channel.with_open_bin path (fun output ->
      Logger.configure ~format ~output ();
      ignore
        (S.responses
           (fun ~sleep:_ req ->
             id := Request.id req;
             Logger.info "Signed up" ~ctx:[ ("user", `Int 42) ];
             Kirin.text "ok")
           (last "/"));
      Logger.configure ~output:stderr ());
    let lines = In_channel.with_open_bin path In_channel.input_lines in
    Sys.remove path;
    (List.find (fun line -> T.contains line "Signed up") lines, !id)
  in
  let text, id = line `Text in
  check Alcotest.bool text true
    (String.ends_with ~suffix:(Printf.sprintf " Signed up user=42 request=%s" id) text);
  let json, id = line `Json in
  check Alcotest.bool json true
    (String.ends_with
       ~suffix:(Printf.sprintf {|"message":"Signed up","context":{"user":42},"request_id":"%s"}|} id)
       json)

(* -- Random ids ------------------------------------------------------------- *)

let some_ids () = List.init 1000 (fun _ -> Request.id (Request.make `GET "/"))

let domains () =
  let ids = List.map Domain.join (List.init 3 (fun _ -> Domain.spawn some_ids)) in
  check_random "in every domain" (List.concat (some_ids () :: ids))

(* The state of the generator is copied too. This comes before there is a second
   domain: OCaml does not fork then. *)
let a_forked_process () =
  let before = some_ids () in
  let path = Filename.temp_file "kirin-request-id" ".ids" in
  let write () =
    Out_channel.with_open_bin path (fun channel ->
      List.iter (fun id -> output_string channel (id ^ "\n")) (some_ids ()))
  in
  (match Unix.fork () with
   | 0 -> Unix._exit (match write () with () -> 0 | exception _ -> 1)
   | child -> ignore (Unix.waitpid [] child : int * Unix.process_status));
  let of_child = In_channel.with_open_bin path In_channel.input_lines in
  Sys.remove path;
  check Alcotest.int "the child has some" 1000 (List.length of_child);
  check_random "in both processes" (List.concat [ before; some_ids (); of_child ])

let test name fn = Alcotest.test_case name `Quick fn

let () =
  Alcotest.run "request id"
    [
      ("a forked process", [ test "other ids" a_forked_process ]);
      ( "in the response",
        [
          test "every response" every_response;
          test "the one of the application" the_one_of_the_application;
        ] );
      ("from a proxy", [ test "which are taken" from_a_proxy; test "the wrong one" the_wrong_id ]);
      ( "in the log",
        [
          test "whoever writes" whoever_writes;
          test "requests without a handler" requests_without_a_handler;
          test "outside of requests" outside_of_requests;
          test "in a line" in_a_line;
        ] );
      ("random ids", [ test "domains" domains ]);
    ]
