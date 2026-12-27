(* Further tries, for a program that has asked for them. *)

open Scripted_server

let limits = Client.Limits.default
let forever = { limits with whole = infinity }
let get ?retries ?(limits = limits) client = Client.get client url ?retries ~limits

(* One answer for each request, whatever connection it comes over, and the last one for
   all that follow. [times] has the time of each request. *)
let answers texts =
  let times = ref [] and left = ref texts in
  let script =
    serve (fun c _ ->
      times := !times @ [ c.now () ];
      match !left with
      | [] -> failwith "a request without an answer"
      | [ last ] -> send c last
      | next :: others ->
        left := others;
        send c next)
  in
  script, times

let unavailable ?headers () = response ~status:"503 Later" ?headers "later"

let only_when_asked_for () =
  let script, times = answers [ unavailable (); hello ] in
  run script @@ fun client _ ->
  check_outcome "without it" (Ok (503, "later")) (get client);
  check_int "one request" 1 (List.length !times);
  check_outcome "a number of 0" (Ok (200, "hello")) (get client ~retries:0)

let which_answers () =
  let tries status =
    let script, times = answers [ response ~status "no"; hello ] in
    run script (fun client _ -> ignore (get client ~retries:1));
    List.length !times
  in
  List.iter
    (fun status -> check_int status 2 (tries status))
    [ "429 Too Many Requests"; "502 Bad Gateway"; "503 Unavailable"; "504 Timeout" ];
  List.iter
    (fun status -> check_int status 1 (tries status))
    [ "200 OK"; "400 Bad"; "401 Who"; "404 No"; "408 Slow"; "409 Conflict"; "500 Bad"; "501 No" ]

let how_often () =
  let script, times = answers [ unavailable () ] in
  run script (fun client _ ->
    check_outcome "the last answer counts" (Ok (503, "later")) (get client ~retries:2);
    check_int "one try and two more" 3 (List.length !times));
  let script, times = answers [ unavailable (); hello ] in
  run script (fun client _ ->
    check_outcome "a POST as well" (Ok (200, "hello"))
      (Client.post client url ~retries:5 ~body:(Client.form [])));
  check_int "no more than it takes" 2 (List.length !times)

let rec differences = function
  | a :: (b :: _ as rest) -> (b -. a) :: differences rest
  | [ _ ] | [] -> []

(* Half a second, twice as long each time, up to 30, and at least a half of that. *)
let pauses () =
  let measure ?random () =
    let script, times = answers [ unavailable () ] in
    run ?random script (fun client _ -> ignore (get client ~retries:9 ~limits:forever));
    differences !times
  in
  let longest = [ 0.5; 1.; 2.; 4.; 8.; 16.; 30.; 30.; 30. ] in
  let check_all = Alcotest.(check (list (float 0.001))) in
  check_all "with the highest numbers" longest (measure () ~random:Fun.id);
  check_all "with the lowest" (List.map (fun seconds -> seconds /. 2.) longest)
    (measure () ~random:(fun _ -> 0.));
  let one = measure () and another = measure () in
  let check seconds longest =
    if seconds < (longest /. 2.) -. 0.001 || seconds > longest +. 0.001 then
      Alcotest.failf "%.3f s instead of %.2f to %.2f" seconds (longest /. 2.) longest
  in
  List.iter2 check one longest;
  List.iter2 check another longest;
  Alcotest.(check bool) "nobody knows them before" true (one <> another)

(* 2026-12-26 12:00:00 UTC *)
let today = 1_798_286_400.

let retry_after () =
  let pause ?limits value =
    let headers = [ "Retry-After", value ] in
    let script, times = answers [ unavailable ~headers (); hello ] in
    run ~today script (fun client _ -> ignore (get client ~retries:1 ?limits));
    differences !times
  in
  let exactly seconds value =
    Alcotest.(check (list (float 0.001))) value [ seconds ] (pause value)
  in
  let as_without value =
    match pause value with
    | [ seconds ] when seconds <= 0.501 -> ()
    | pauses ->
      Alcotest.failf "%s: %s" value (String.concat ", " (List.map string_of_float pauses))
  in
  exactly 7. "7";
  exactly 9. "Sat, 26 Dec 2026 12:00:09 GMT";
  List.iter as_without [ "0"; "Sat, 26 Dec 2026 11:00:00 GMT"; "soon"; "-5"; "" ];
  Alcotest.(check (list (float 0.001))) "longer than the whole" [] (pause "100");
  Alcotest.(check (list (float 0.001))) "without a whole" [ 100. ] (pause "100" ~limits:forever);
  (* A server that always says the same is no reason to ask it as often as before. *)
  let script, times = answers [ unavailable ~headers:[ "Retry-After", "1" ] () ] in
  run script (fun client _ -> ignore (get client ~retries:4 ~limits:forever));
  let fourth = List.nth (differences !times) 3 in
  Alcotest.(check bool) "it makes no pause shorter" true (fourth >= 1.999)

(* The answer that is there is worth more than a time limit that ends. *)
let no_time_left () =
  let script, _ = answers [ unavailable ~headers:[ "Retry-After", "20" ] () ] in
  run script @@ fun client server ->
  check_outcome "the answer" (Ok (503, "later")) (get client ~retries:3);
  check_seconds "at once" 0. (server.now ())

let which_errors () =
  let no_connection_at_first name failure =
    let attempts = ref 0 in
    let reach _ _ =
      incr attempts;
      if !attempts <= 2 then failure ()
    in
    run ~reach (always hello) @@ fun client _ ->
    check_outcome name (Ok (200, "hello")) (get client ~retries:2 ~limits:forever);
    check_int name 3 !attempts
  in
  no_connection_at_first "refused" refuse;
  no_connection_at_first "no answer at the address" ignore_it;
  let connections = ref 0 in
  let lost_at_first c =
    incr connections;
    if !connections <= 2 then begin
      ignore (read_request c);
      finish c
    end
    else always hello c
  in
  run lost_at_first (fun client _ ->
    check_outcome "lost" (Ok (200, "hello")) (get client ~retries:2);
    check_int "lost" 3 !connections);
  let nonsense, times = answers [ "nonsense\r\n\r\n"; hello ] in
  run nonsense (fun client _ -> ignore (get client ~retries:2));
  check_int "what cannot be read" 1 (List.length !times);
  let lookups = ref 0 in
  let look_up _ _ = incr lookups in
  run ~names:[] ~look_up (always hello) (fun client _ ->
    check_outcome "an unknown name" (failed ~sent:false Unknown_host) (get client ~retries:2);
    check_int "an unknown name" 3 !lookups);
  run ~allow:(fun _ -> false) (always hello) (fun client server ->
    check_outcome "an address that is not allowed" (failed ~sent:false Forbidden_address)
      (get client ~retries:2);
    check_int "it is looked up once" 1 (List.length server.lookups))

(* What a function has seen cannot be taken back. *)
let not_after_the_function () =
  let short = "HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nhell" in
  let calls = ref 0 in
  let script c =
    ignore (read_request c);
    send c short;
    finish c
  in
  run script @@ fun client server ->
  let result =
    Client.with_response client `GET url ~retries:3 (fun (response : _ Client.response) ->
      incr calls;
      Client.Body.to_string response.body)
  in
  Alcotest.(check (result string error)) "the failure" (failed Connection_lost) result;
  check_int "one call" 1 !calls;
  check_int "one request" 1 (count server)

(* The function gets only the response that counts. *)
let the_function_sees_the_last_one () =
  let script, _ = answers [ unavailable (); unavailable (); hello ] in
  run script @@ fun client _ ->
  let seen = ref [] in
  let result =
    Client.with_response client `GET url ~retries:3 (fun (response : _ Client.response) ->
      seen := Http.Status.to_int response.status :: !seen)
  in
  Alcotest.(check (result unit error)) "it returns" (Ok ()) result;
  Alcotest.(check (list int)) "what it has seen" [ 200 ] !seen

let tests =
  [
    Alcotest.test_case "only when asked for" `Quick only_when_asked_for;
    Alcotest.test_case "which answers" `Quick which_answers;
    Alcotest.test_case "how often" `Quick how_often;
    Alcotest.test_case "pauses" `Quick pauses;
    Alcotest.test_case "Retry-After" `Quick retry_after;
    Alcotest.test_case "no time left" `Quick no_time_left;
    Alcotest.test_case "which errors" `Quick which_errors;
    Alcotest.test_case "not after the function" `Quick not_after_the_function;
    Alcotest.test_case "the function sees the last one" `Quick the_function_sees_the_last_one;
  ]
