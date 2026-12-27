(* The three doors, on a network in memory. *)

module Client = Kirin_client
module T = Kirin_testing

let origin = "http://localhost"

(* An answer of the API that its document does not describe is an exception, and so a 500. *)
let as_declared routes handler req =
  let response = handler req in
  Option.iter failwith (Kirin.Api.differs routes req response);
  response

let with_board fn =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  match Kirin_db.connect ~sw ~env "sqlite3::memory:" with
  | Error error -> Alcotest.fail (Kirin_db.error_to_string error)
  | Ok db ->
    let t = T.create ~sw ~env () and routes = Board.routes db in
    T.serve t origin (as_declared routes (Kirin.router routes));
    fn t

let check_status name expected (answer : string Client.response) =
  Alcotest.(check int) name expected (Http.Status.to_int answer.status)

let check_shows name part (answer : string Client.response) =
  Alcotest.(check bool) name true
    (match Str.search_forward (Str.regexp_string part) answer.body 0 with
     | (_ : int) -> true
     | exception Not_found -> false)

(* {1 Somebody with a browser} *)

let send visitor path fields =
  let url = origin ^ path in
  T.ok
    (Client.post visitor url ~body:(Client.form fields) ~headers:(T.from_the_site_itself url)
       ~redirects:1)

let log_in t name =
  let visitor = T.visitor t in
  check_status (name ^ " sees the board") 200 (send visitor "/login" [ ("name", name) ]);
  visitor

let make_token visitor =
  let page = (send visitor "/tokens" []).body in
  ignore (Str.search_forward (Str.regexp "<code>\\([^<]+\\)</code>") page 0 : int);
  Str.matched_group 1 page

(* {1 A program and a model} *)

let by token = [ ("Authorization", "Bearer " ^ token) ]

let ask t token ?body meth path =
  T.ok (Client.request (T.client t) meth (origin ^ path) ~headers:(by token) ?body)

(* What a client of MCP sends when a model uses a tool, and the result. *)
let use t token tool arguments =
  let version = "2026-07-28" and meth = "tools/call" in
  let meta =
    [ ("io.modelcontextprotocol/protocolVersion", `String version);
      ("io.modelcontextprotocol/clientCapabilities", `Assoc []) ]
  in
  let params =
    [ ("name", `String tool); ("arguments", `Assoc arguments); ("_meta", `Assoc meta) ]
  in
  let message =
    [ ("jsonrpc", `String "2.0"); ("id", `Int 1); ("method", `String meth);
      ("params", `Assoc params) ]
  in
  let headers =
    [ ("MCP-Protocol-Version", version); ("Mcp-Method", meth); ("Mcp-Name", tool) ] @ by token
  in
  let answer =
    T.ok (Client.post (T.client t) (origin ^ "/mcp") ~headers ~body:(Client.json (`Assoc message)))
  in
  Yojson.Safe.Util.member "result" (Yojson.Safe.from_string answer.body)

(* {1 Tests} *)

let task ~is_done =
  `Assoc
    [ ("id", `Int 1); ("text", `String "Water the plants"); ("is_done", `Bool is_done);
      ("added_by", `String "Ann") ]

let json =
  Alcotest.testable
    (fun ppf json -> Format.pp_print_string ppf (Yojson.Safe.to_string json))
    Yojson.Safe.equal

let one_board () =
  with_board @@ fun t ->
  let ann = log_in t "Ann" in
  let token = make_token ann in
  let on_the_page part =
    check_shows (part ^ " is on the page") part (T.ok (Client.get ann (origin ^ "/")))
  in
  T.ok
    (Client.with_response ann `GET (origin ^ "/changes") (fun response ->
       let events = Client.Events.of_body response.body in
       let hears what =
         let event = Option.map (fun { Client.Events.event; _ } -> event) (Client.Events.next events) in
         Alcotest.(check (option string)) ("the page hears " ^ what) (Some "changed") event
       in
       hears "how things are";
       let result = use t token "add_task" [ ("text", `String "Water the plants") ] in
       Alcotest.check json "a model adds a task"
         (`Assoc [ ("task", task ~is_done:false) ])
         (Yojson.Safe.Util.member "structuredContent" result);
       hears "of the model";
       on_the_page "Water the plants (Ann)";
       let answer = ask t token `POST "/api/tasks/1/done" in
       Alcotest.check json "a program says that it is done" (task ~is_done:true)
         (Yojson.Safe.from_string answer.body);
       hears "of the program";
       on_the_page "<s>Water the plants</s>"))

let who_may () =
  with_board @@ fun t ->
  let ann = log_in t "Ann" in
  let text = [ ("text", "Water the plants") ] in
  check_shows "a stranger has to log in" "Who are you?" (send (T.visitor t) "/tasks" text);
  let url = origin ^ "/tasks" in
  let forged = Client.post ann url ~body:(Client.form text) ~headers:(T.from_another_site ann url) in
  check_status "another site, with the cookie of Ann" 403 (T.ok forged);
  check_status "a token that nobody has made" 401 (ask t "a-guess" `GET "/api/tasks");
  let answer = ask t (make_token ann) `GET "/api/tasks" in
  Alcotest.(check string) "none of them has added anything" "[]" answer.body

(* The same rule for the form, the API and the tool. *)
let what_fits () =
  with_board @@ fun t ->
  let ann = log_in t "Ann" in
  let token = make_token ann in
  check_status "a form" 400 (send ann "/tasks" [ ("text", "") ]);
  let body = Client.json (`Assoc [ ("text", `String "") ]) in
  check_status "a program" 400 (ask t token `POST "/api/tasks" ~body);
  let is_refused what tool arguments =
    Alcotest.check json what (`Bool true)
      (Yojson.Safe.Util.member "isError" (use t token tool arguments))
  in
  is_refused "a model" "add_task" [ ("text", `String "") ];
  is_refused "a task that is not there" "finish_task" [ ("id", `Int 7) ];
  check_status "the same for a program" 404 (ask t token `POST "/api/tasks/7/done")

let () =
  Alcotest.run "examples/board"
    [
      ( "Board",
        [
          ("one for all", `Quick, one_board);
          ("who may", `Quick, who_may);
          ("what fits", `Quick, what_fits);
        ] );
    ]
