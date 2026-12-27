(* What [Kirin.provide] makes known is there for all code that runs for the request,
   and for nobody else. *)

module C = Test_client
module Request = Kirin.Request
module Response = Kirin.Response
module S = Test_served

let key : string Eio.Fiber.key = Eio.Fiber.create_key ()

(* As deep in a view: nobody has passed it a request. *)
let look seen where = seen := (where, Eio.Fiber.get key) :: !seen

let check_seen app targets expected =
  let seen = ref [] in
  let app ~sleep req =
    let response = app ~look:(look seen) ~sleep req in
    look seen "outside";
    response
  in
  let wire = String.concat "" (List.map (fun target -> C.request target) targets) in
  ignore (S.exchange app wire : string);
  Alcotest.(check (list (pair string (option string))))
    "who sees what" expected (List.rev !seen)

let everywhere () =
  let handler ~look ~sleep req =
    look "handler";
    match Request.path req with
    | "/a" ->
      Request.background req (fun () -> sleep 1.; look "background");
      Kirin.text "ok"
    | "/b" ->
      let later = Request.fork req (fun () -> sleep 2.; look "fork") in
      Response.stream (fun send -> look "stream"; Eio.Promise.await_exn later; send "b")
    | _ -> Response.upgrade ~protocol:"c" (fun _ -> sleep 2.; look "upgrade")
  in
  check_seen
    (fun ~look ~sleep -> Kirin.provide key Request.path (handler ~look ~sleep))
    [ "/a"; "/b"; "/c" ]
    [
      ("handler", Some "/a"); ("outside", None);
      ("handler", Some "/b"); ("outside", None); ("stream", Some "/b");
      ("background", Some "/a"); ("fork", Some "/b");
      ("handler", Some "/c"); ("outside", None); ("upgrade", Some "/c");
    ]

(* The inner one counts, and only inside. *)
let twice () =
  let show name inner ~look ~sleep:_ =
    Kirin.provide key (fun _ -> name) (fun req ->
      let response = inner req in
      look ("after " ^ name);
      response)
  in
  check_seen
    (fun ~look ~sleep ->
      show "outer" ~look ~sleep
        (show "inner" ~look ~sleep (fun _ -> look "handler"; Kirin.text "ok")))
    [ "/" ]
    [
      ("handler", Some "inner"); ("after inner", Some "inner"); ("after outer", Some "outer");
      ("outside", None);
    ]

let () =
  Alcotest.run "provide"
    [
      ( "a value for all code of a request",
        [
          Alcotest.test_case "wherever it runs" `Quick everywhere;
          Alcotest.test_case "twice" `Quick twice;
        ] );
    ]
