(* The server of this example on a network in memory, where the test plays GitHub. Nothing
   is asked over the internet, and the seconds that somebody waits take no time. *)

module Client = Kirin_client
module T = Kirin_testing

(* Here the server also asks itself. *)
let home = Printf.sprintf "http://127.0.0.1:%d" App.port

let with_app ~github fn =
  T.run @@ fun t ->
  T.serve t "https://api.github.com" github;
  T.serve t home (App.routes (T.client t));
  fn t (T.client t)

let a_release () =
  let latest req =
    let tag = Kirin.param "owner" req ^ "-" ^ Kirin.param "project" req in
    Kirin.json (`Assoc [ "id", `Int 7; "tag_name", `String tag; "published_at", `Null ])
  in
  let github = Kirin.router [ Kirin.get "/repos/:owner/:project/releases/latest" latest ] in
  with_app ~github @@ fun _ client ->
  let answer = T.ok (Client.get client (home ^ "/releases/ocaml/dune")) in
  Alcotest.(check string) "what is left of it" {|{"name":"ocaml-dune","published":null}|}
    answer.body

let no_release () =
  let check name github ~asked expected =
    let requests = ref 0 in
    let github req = incr requests; github req in
    with_app ~github @@ fun _ client ->
    (* The server gives up after 20 seconds, so its visitor has to wait for longer. *)
    let limits = { Client.Limits.default with whole = 60. } in
    let answer = T.ok (Client.get client (home ^ "/releases/ocaml/dune") ~limits) in
    Alcotest.(check int) name expected (Http.Status.to_int answer.status);
    Alcotest.(check int) (name ^ ": requests") asked !requests
  in
  check "there is none" (fun _ -> Kirin.not_found ()) ~asked:1 404;
  check "something else" (fun _ -> Kirin.json (`Assoc [])) ~asked:1 502;
  check "not now" (fun _ -> Kirin.problem `Service_unavailable) ~asked:3 502;
  check "no answer" (fun _ -> Kirin.Time_compat.sleep 25.; Kirin.empty `OK) ~asked:1 504

let counting () =
  with_app ~github:(fun _ -> Kirin.not_found ()) @@ fun t client ->
  let start = T.now t and seen = ref [] in
  let see (event : Client.Events.event) = seen := (event.data, T.now t -. start) :: !seen in
  T.ok
    (Client.with_response client `GET (home ^ "/count") (fun response ->
       Client.Events.iter see (Client.Events.of_body response.body)));
  let expected =
    List.init 10 (fun i -> Printf.sprintf "%d of 10" (i + 1), 0.5 *. float_of_int (i + 1))
  in
  Alcotest.(check (list (pair string (float 0.01)))) "each one when it is there" expected
    (List.rev !seen)

let () =
  Alcotest.run "examples/http_client"
    [
      "Releases", [ "one", `Quick, a_release; "none", `Quick, no_release ];
      "Counting", [ "a stream", `Quick, counting ];
    ]
