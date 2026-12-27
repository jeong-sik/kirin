(* How many requests a client may send, on a clock that a test moves. *)

module Ratelimit = Kirin.Ratelimit
module Request = Kirin.Request
module Response = Kirin.Response

(* The one of [Eio_mock] writes a line for every step. *)
module Clock = struct
  type t = float ref
  type time = float

  let now time = !time
  let sleep_until _ _ = failwith "nobody sleeps here"
end

let with_clock fn =
  let time = ref 0. in
  Kirin.Time_compat.set_clock (Eio.Resource.T (time, Eio.Time.Pi.clock (module Clock)));
  Fun.protect ~finally:Kirin.Time_compat.clear_clock (fun () -> fn ~at:(fun now -> time := now))

(* Not 0, because a float for the time of today is not exact. *)
let today = 1_800_000_000.

let answer = function
  | Ok remaining -> Printf.sprintf "%d more" remaining
  | Error seconds -> Printf.sprintf "in %.3gs" seconds

let check_answers name expected answers =
  Alcotest.(check (list string)) name expected (List.map answer answers)

(* -- Counting --------------------------------------------------------------- *)

let all_at_once_and_then_evenly () =
  with_clock @@ fun ~at ->
  let limit = Ratelimit.create ~requests:5 ~per:60. in
  let take () = Ratelimit.take limit "a" in
  at today;
  check_answers "all at once"
    [ "4 more"; "3 more"; "2 more"; "1 more"; "0 more"; "in 12s"; "in 12s" ]
    (List.init 7 (fun _ -> take ()));
  at (today +. 11.);
  check_answers "not yet" [ "in 1s" ] [ take () ];
  at (today +. 12.);
  check_answers "the next one" [ "0 more"; "in 12s" ] (List.init 2 (fun _ -> take ()));
  at (today +. 48.);
  check_answers "three have come back" [ "2 more" ] [ take () ];
  at (today +. 1000.);
  check_answers "never more than all" [ "4 more" ] [ take () ]

(* Also when the time of today, or a part of [per], has no exact float. *)
let exactly_as_many =
  let open QCheck2 in
  let gen =
    Gen.(
      triple (int_range 1 3000)
        (oneof (List.map pure [ 0.7; 1.; 10.; 60.; 3600.; 86400. ]))
        (float_bound_inclusive 1e6))
  in
  let print (requests, per, later) = Printf.sprintf "%d per %g, %f later" requests per later in
  Test.make ~name:"exactly as many as it says" ~count:300 ~print gen (fun (requests, per, later) ->
    with_clock @@ fun ~at ->
    at (today +. later);
    let limit = Ratelimit.create ~requests ~per in
    let answers = List.init (requests + 1) (fun _ -> Ratelimit.take limit "a") in
    let expected = List.init requests (fun i -> Ok (requests - 1 - i)) in
    List.for_all2 (fun a b -> a = b) (List.filteri (fun i _ -> i < requests) answers) expected
    && Result.is_error (List.nth answers requests))

let a_clock_that_is_set_back () =
  with_clock @@ fun ~at ->
  let limit = Ratelimit.create ~requests:2 ~per:10. in
  at today;
  ignore (List.init 3 (fun _ -> Ratelimit.take limit "a"));
  at (today -. 3600.);
  check_answers "nobody waits for an hour" [ "in 5s" ] [ Ratelimit.take limit "a" ];
  at (today -. 3595.);
  check_answers "and it goes on" [ "0 more" ] [ Ratelimit.take limit "a" ]

(* The same with seconds in a bucket: it holds [each] for every request, and gets one
   more every second. *)
let like_a_bucket =
  let open QCheck2 in
  let gen =
    Gen.(triple (int_range 1 6) (int_range 1 7) (list_size (int_range 1 60) (int_range 0 12)))
  in
  let print (requests, each, pauses) =
    Printf.sprintf "%d requests, one every %ds, after %s" requests each
      (String.concat " " (List.map string_of_int pauses))
  in
  Test.make ~name:"like a bucket that fills up" ~count:1000 ~print gen (fun (requests, each, pauses) ->
    with_clock @@ fun ~at ->
    let full = requests * each in
    let limit = Ratelimit.create ~requests ~per:(float_of_int full) in
    let step (now, bucket) pause =
      let now = now + pause and bucket = Int.min full (bucket + pause) in
      at (today +. float_of_int now);
      let bucket, expected =
        if bucket >= each then (bucket - each, Ok ((bucket - each) / each))
        else (bucket, Error (float_of_int (each - bucket)))
      in
      let got = Ratelimit.take limit "a" in
      if not (String.equal (answer got) (answer expected)) then
        Test.fail_reportf "after %ds: %s, not %s" now (answer got) (answer expected);
      (now, bucket)
    in
    ignore (List.fold_left step (0, full) pauses : int * int);
    true)

(* -- So many a day ---------------------------------------------------------- *)

let check_day = Alcotest.(check (list (result int (float 1e-6))))
let hour = 3600.
let day = 24. *. hour

let all_of_them_at_midnight () =
  with_clock @@ fun ~at ->
  let limit = Ratelimit.daily ~requests:2 ~at:(0, 0) ~utc_offset:9. in
  let take key = Ratelimit.take limit key in
  (* 17:00 in Seoul. *)
  at today;
  check_day "until midnight there" [ Ok 1; Ok 0; Error (7. *. hour); Error (7. *. hour) ]
    (List.map take [ "a"; "a"; "a"; "a" ]);
  check_day "another key" [ Ok 1 ] [ take "b" ];
  at (today +. (7. *. hour) -. 0.5);
  check_day "nothing comes back before" [ Error 0.5 ] [ take "a" ];
  at (today +. (7. *. hour));
  check_day "all at once" [ Ok 1; Ok 0; Error day ] (List.map take [ "a"; "a"; "a" ]);
  at (today +. (30. *. day));
  check_day "after a month" [ Ok 1 ] [ take "a" ]

(* Somebody else counts for each day, whose number is that of the days since 1970 there. *)
let as_a_list_for_each_day =
  let open QCheck2 in
  let gen =
    Gen.(
      quad (int_range 1 5)
        (pair (int_range 0 23) (int_range 0 59))
        (oneof_list [ -12.; -3.5; 0.; 5.75; 9.; 14. ])
        (list_size (int_range 1 60) (pair (int_range 0 40_000) (oneof_list [ "a"; "b" ]))))
  in
  let print (requests, (hours, minutes), utc_offset, steps) =
    Printf.sprintf "%d from %02d:%02d on, at UTC%+g: %s" requests hours minutes utc_offset
      (String.concat " " (List.map (fun (pause, key) -> Printf.sprintf "%s after %ds" key pause) steps))
  in
  Test.make ~name:"like a list for each day" ~count:500 ~print gen
    (fun (requests, (hours, minutes), utc_offset, steps) ->
      with_clock @@ fun ~at ->
      let limit = Ratelimit.daily ~requests ~at:(hours, minutes) ~utc_offset in
      let of_day = Hashtbl.create 16 in
      let step now (pause, key) =
        let now = now + pause in
        at (today +. float_of_int now);
        let there =
          int_of_float today + now + int_of_float (utc_offset *. hour) - (((hours * 60) + minutes) * 60)
        in
        let number = there / 86_400 and passed = there mod 86_400 in
        let used = Option.value (Hashtbl.find_opt of_day (number, key)) ~default:0 in
        Hashtbl.replace of_day (number, key) (used + 1);
        let expected =
          if used < requests then Ok (requests - used - 1) else Error (float_of_int (86_400 - passed))
        in
        let got = Ratelimit.take limit key in
        if got <> expected then
          Test.fail_reportf "%s after %ds: %s, not %s" key now (answer got) (answer expected);
        now
      in
      ignore (List.fold_left step 0 steps : int);
      true)

let a_day_when_the_clock_is_set () =
  with_clock @@ fun ~at ->
  let limit = Ratelimit.daily ~requests:3 ~at:(0, 0) ~utc_offset:0. in
  let take () = Ratelimit.take limit "a" in
  let midnight = day *. Float.ceil (today /. day) in
  at (midnight +. (365. *. day));
  check_day "the clock is a year ahead" [ Ok 2 ] [ take () ];
  at (midnight -. 60.);
  check_day "right again" [ Ok 2 ] [ take () ];
  at (midnight +. 5.);
  check_day "the next day" [ Ok 2 ] [ take () ];
  at (midnight -. 5.);
  check_day "a little too early once more" [ Ok 1; Ok 0; Error (day +. 5.) ] (List.init 3 (fun _ -> take ()));
  at (midnight +. day);
  check_day "and the one after that" [ Ok 2 ] [ take () ]

let each_has_its_own () =
  with_clock @@ fun ~at ->
  at today;
  let strict = Ratelimit.create ~requests:1 ~per:60. in
  let generous = Ratelimit.create ~requests:1000 ~per:60. in
  let take = Ratelimit.take in
  check_answers "two keys" [ "0 more"; "0 more" ] [ take strict "a"; take strict "b" ];
  (* It would be no limit for a login if any other page could fill it up again. *)
  check_answers "two limits" [ "999 more"; "in 60s" ] [ take generous "a"; take strict "a" ]

let several_domains () =
  with_clock @@ fun ~at ->
  at today;
  let limit = Ratelimit.create ~requests:5000 ~per:60. in
  let count () =
    List.length (List.filter Result.is_ok (List.init 2000 (fun _ -> Ratelimit.take limit "a")))
  in
  let domains = List.init 4 (fun _ -> Domain.spawn count) in
  Alcotest.(check int) "not one too many" 5000
    (List.fold_left (fun sum domain -> sum + Domain.join domain) 0 domains)

(* -- What is kept ----------------------------------------------------------- *)

let check_memory what limit ~words =
  let kept = Obj.reachable_words (Obj.repr limit) in
  if kept > words then Alcotest.failf "%s: %d words, more than %d" what kept words

(* Far less than a word for each of 100,000 clients. *)
let hardly_anything = 1000

(* Clients come and go, and what is known about them must go too. *)
let clients_that_have_left () =
  with_clock @@ fun ~at ->
  let one_after_another = Ratelimit.create ~requests:10 ~per:1. in
  for i = 1 to 100_000 do
    at (today +. float_of_int i);
    ignore (Ratelimit.take one_after_another (string_of_int i))
  done;
  check_memory "one after another" one_after_another ~words:hardly_anything;
  let all_at_once () =
    let limit = Ratelimit.create ~requests:10 ~per:60. in
    at today;
    for i = 1 to 100_000 do
      ignore (Ratelimit.take limit (string_of_int i))
    done;
    limit
  in
  let before_a_quiet_time = all_at_once () in
  at (today +. 120.);
  ignore (Ratelimit.take before_a_quiet_time "a");
  check_memory "all at once, and then hardly anybody" before_a_quiet_time ~words:hardly_anything;
  let among_others = all_at_once () in
  for i = 1 to 12 do
    at (today +. (10. *. float_of_int i));
    ignore (Ratelimit.take among_others "a")
  done;
  check_memory "all at once, while others go on" among_others ~words:hardly_anything

let after_a_day () =
  with_clock @@ fun ~at ->
  at today;
  let limit = Ratelimit.daily ~requests:10 ~at:(0, 0) ~utc_offset:0. in
  for i = 1 to 50_000 do
    ignore (Ratelimit.take limit (string_of_int i))
  done;
  at (today +. day);
  ignore (Ratelimit.take limit "a");
  check_memory "on the next day" limit ~words:hardly_anything

(* Whoever can make up a new key each time could fill the memory with them. *)
let more_and_more_clients () =
  with_clock @@ fun ~at ->
  at today;
  let known limit i = Result.is_error (Ratelimit.take limit (string_of_int i)) in
  let check name limit =
    for i = 1 to 350_000 do
      ignore (Ratelimit.take limit (string_of_int i))
    done;
    (* About 9 words for each of 200,000. *)
    check_memory name limit ~words:2_400_000;
    Alcotest.(check (list bool)) (name ^ ": the last 100,000, and one long ago") [ true; true; false ]
      (List.map (known limit) [ 350_000; 250_001; 1 ])
  in
  check "evenly" (Ratelimit.create ~requests:1 ~per:60.);
  check "a day" (Ratelimit.daily ~requests:1 ~at:(0, 0) ~utc_offset:0.)

(* What the crowd pushes into the older table has to stay there as long as it counts. *)
let not_forgotten_too_early () =
  with_clock @@ fun ~at ->
  let limit = Ratelimit.create ~requests:1 ~per:60. in
  at today;
  ignore (Ratelimit.take limit "the first");
  at (today +. 50.);
  ignore (Ratelimit.take limit "a");
  for i = 1 to 100_000 do
    ignore (Ratelimit.take limit (string_of_int i))
  done;
  at (today +. 65.);
  check_answers "15 seconds later" [ "in 45s" ] [ Ratelimit.take limit "a" ]

(* Whoever chooses a key could fill the memory with it. *)
let long_keys () =
  with_clock @@ fun ~at ->
  at today;
  let limit = Ratelimit.create ~requests:1 ~per:60. in
  let clients = 1000 in
  let key i = String.make 10_000 'a' ^ string_of_int i in
  let take i = Ratelimit.take limit (key i) in
  check_answers "each has its own, also when only the end is different" [ "0 more"; "0 more"; "in 60s" ]
    (List.map take [ 1; 2; 1 ]);
  let digest = Digestif.SHA256.(to_raw_string (digest_string (key 1))) in
  check_answers "what is kept of a long key is no key itself" [ "0 more" ] [ Ratelimit.take limit digest ];
  for i = 3 to clients do
    ignore (take i)
  done;
  check_memory "of keys with 10 KB" limit ~words:(30 * clients)

let settings_that_make_no_sense () =
  let refused what ~requests ~per =
    match Ratelimit.create ~requests ~per with
    | exception Invalid_argument _ -> ()
    | _ -> Alcotest.failf "%s: accepted" what
  in
  refused "no requests" ~requests:0 ~per:60.;
  refused "no time" ~requests:1 ~per:0.;
  refused "less than no time" ~requests:1 ~per:(-1.);
  refused "NaN" ~requests:1 ~per:nan;
  refused "for ever" ~requests:1 ~per:infinity;
  refused "longer than a time can be" ~requests:1 ~per:1e10;
  let refused what ?(requests = 1) ?(at = (0, 0)) ?(utc_offset = 0.) () =
    match Ratelimit.daily ~requests ~at ~utc_offset with
    | exception Invalid_argument _ -> ()
    | _ -> Alcotest.failf "%s: accepted" what
  in
  refused "no requests in a day" ~requests:0 ();
  refused "no such time" ~at:(24, 0) ();
  refused "no such place" ~utc_offset:15. ()

(* -- As a middleware -------------------------------------------------------- *)

let tcp text = `Tcp (Option.get (Kirin.Ip.parse text), 4711)
let request ?peer ?headers () = Request.make `GET "/" ?peer ?headers

(* The status, the limit, what is left of it, the seconds until all of it is back, and those
   until the next request may come. *)
let what_it_says response =
  let field name = Option.value (Response.header name response) ~default:"-" in
  string_of_int (Response.status_code response)
  :: List.map field [ "x-ratelimit-limit"; "x-ratelimit-remaining"; "x-ratelimit-reset"; "retry-after" ]

let check_response name expected response =
  Alcotest.(check (list string)) name expected (what_it_says response)

let the_answer () =
  with_clock @@ fun ~at ->
  at today;
  let app = Kirin.rate_limit 2 ~per:60. (fun _ -> Kirin.text "ok") in
  let check name expected = check_response name expected (app (request ())) in
  check "the first" [ "200"; "2"; "1"; "30"; "-" ];
  at (today +. 0.5);
  check "the second, in whole seconds" [ "200"; "2"; "0"; "60"; "-" ];
  check "one too many" [ "429"; "2"; "0"; "60"; "30" ];
  Alcotest.(check string) "a problem" {|{"title":"Too Many Requests","status":429}|}
    (Response.body_to_string (app (request ())))

(* The example of the README. A client has to know about the limit that it reaches first. *)
let one_inside_of_another () =
  with_clock @@ fun ~at ->
  at today;
  let ok _ = Kirin.text "ok" in
  let login = Kirin.through [ Kirin.rate_limit 5 ~per:60. ] [ Kirin.post "/login" ok ] in
  let app = Kirin.rate_limit 300 ~per:60. (Kirin.router (Kirin.get "/" ok :: login)) in
  let check name expected meth target = check_response name expected (app (Request.make meth target)) in
  List.iteri
    (fun i expected -> check (Printf.sprintf "login %d" (i + 1)) expected `POST "/login")
    [ [ "200"; "5"; "4"; "12"; "-" ]; [ "200"; "5"; "3"; "24"; "-" ]; [ "200"; "5"; "2"; "36"; "-" ];
      [ "200"; "5"; "1"; "48"; "-" ]; [ "200"; "5"; "0"; "60"; "-" ]; [ "429"; "5"; "0"; "60"; "12" ];
      [ "429"; "5"; "0"; "60"; "12" ] ];
  check "another page" [ "200"; "300"; "292"; "2"; "-" ] `GET "/"

let a_failure () =
  with_clock @@ fun ~at ->
  at today;
  let app = Kirin.rate_limit 2 ~per:60. (fun _ -> failwith "broken") in
  let response = Kirin.Server.answer app (request ()) in
  Alcotest.(check int) "status" 500 (Response.status_code response);
  Alcotest.(check (option string)) "it counts" (Some "1")
    (Response.header "x-ratelimit-remaining" response)

(* Whether [other] is somebody else than [one]. *)
let who_is_who () =
  with_clock @@ fun ~at ->
  at today;
  let check name ?headers one other expected =
    let app = Kirin.rate_limit 1 ~per:60. (fun _ -> Kirin.text "ok") in
    let status peer = Response.status_code (app (request ~peer ?headers ())) in
    Alcotest.(check int) (name ^ ": the first") 200 (status one);
    Alcotest.(check int) name (if expected then 200 else 429) (status other)
  in
  check "another port" (tcp "192.0.2.1") (`Tcp (Option.get (Kirin.Ip.parse "192.0.2.1"), 5)) false;
  check "another address" (tcp "192.0.2.1") (tcp "192.0.2.2") true;
  check "another address in the same IPv6 network" (tcp "2001:db8::1") (tcp "2001:db8::ffff:1") false;
  check "another IPv6 network" (tcp "2001:db8::1") (tcp "2001:db8:0:1::1") true;
  check "a Unix socket" (`Unix "/a") (`Unix "/b") false;
  check "a field that anybody can write" ~headers:[ ("x-forwarded-for", "192.0.2.77") ]
    (tcp "192.0.2.1") (tcp "192.0.2.1") false

let behind_a_proxy () =
  with_clock @@ fun ~at ->
  at today;
  let app =
    Kirin.behind_proxies [ "10.0.0.0/8" ] @@ Kirin.rate_limit 1 ~per:60. (fun _ -> Kirin.text "ok")
  in
  let status client =
    Response.status_code
      (app (request ~peer:(tcp "10.0.0.1") ~headers:[ ("x-forwarded-for", client) ] ()))
  in
  Alcotest.(check (list int)) "each client has its own" [ 200; 200; 429; 429 ]
    (List.map status [ "192.0.2.1"; "192.0.2.2"; "192.0.2.1"; "6.6.6.6, 192.0.2.2" ])

let a_day_as_a_middleware () =
  with_clock @@ fun ~at ->
  let limit = Ratelimit.daily ~requests:2 ~at:(0, 0) ~utc_offset:9. in
  let app = Ratelimit.middleware limit (fun _ -> Kirin.text "ok") in
  at (today +. 0.5);
  let check name expected = check_response name expected (app (request ())) in
  check "the first" [ "200"; "2"; "1"; "25200"; "-" ];
  check "the second" [ "200"; "2"; "0"; "25200"; "-" ];
  check "one too many" [ "429"; "2"; "0"; "25200"; "25200" ]

let by_another_key () =
  with_clock @@ fun ~at ->
  at today;
  let key req = Option.value (Kirin.header "x-api-key" req) ~default:"" in
  let app = Kirin.rate_limit 1 ~per:60. ~key (fun _ -> Kirin.text "ok") in
  let status key = Response.status_code (app (request ~headers:[ ("x-api-key", key) ] ())) in
  Alcotest.(check (list int)) "each key has its own" [ 200; 200; 429 ] (List.map status [ "a"; "b"; "a" ])

let one_limit_for_a_group () =
  with_clock @@ fun ~at ->
  at today;
  let ok _ = Kirin.text "ok" in
  let app =
    Kirin.router
      (Kirin.get "/free" ok
       :: Kirin.through [ Kirin.rate_limit 2 ~per:60. ] [ Kirin.get "/a" ok; Kirin.get "/b" ok ]
       @ Kirin.scope "/api" [ Kirin.rate_limit 2 ~per:60. ] [ Kirin.get "/c" ok ])
  in
  let status target = Response.status_code (app (Request.make `GET target)) in
  Alcotest.(check (list int)) "all routes count together" [ 200; 200; 429; 429; 200 ]
    (List.map status [ "/a"; "/b"; "/a"; "/b"; "/free" ]);
  Alcotest.(check (list int)) "also what is not there" [ 200; 404; 429 ]
    (List.map status [ "/api/c"; "/api/nothing"; "/api/c" ])

let () =
  let test_case name fn = Alcotest.test_case name `Quick fn in
  Alcotest.run "Rate limit"
    [ ( "counting",
        [ test_case "all at once, and then evenly" all_at_once_and_then_evenly;
          test_case "a clock that is set back" a_clock_that_is_set_back;
          QCheck_alcotest.to_alcotest like_a_bucket;
          QCheck_alcotest.to_alcotest exactly_as_many;
          test_case "a day: all of them at midnight" all_of_them_at_midnight;
          test_case "a day when the clock is set" a_day_when_the_clock_is_set;
          QCheck_alcotest.to_alcotest as_a_list_for_each_day;
          test_case "each has its own" each_has_its_own;
          test_case "several domains" several_domains;
          test_case "settings that make no sense" settings_that_make_no_sense ] );
      ( "what is kept",
        [ test_case "clients that have left" clients_that_have_left;
          test_case "after a day" after_a_day;
          test_case "more and more clients" more_and_more_clients;
          test_case "not forgotten too early" not_forgotten_too_early;
          test_case "long keys" long_keys ] );
      ( "as a middleware",
        [ test_case "the answer" the_answer;
          test_case "one inside of another" one_inside_of_another;
          test_case "a failure" a_failure;
          test_case "who is who" who_is_who;
          test_case "behind a proxy" behind_a_proxy;
          test_case "so many a day" a_day_as_a_middleware;
          test_case "by another key" by_another_key;
          test_case "one limit for a group" one_limit_for_a_group ] ) ]
