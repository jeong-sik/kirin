(* How the client gets a connection to one of the addresses of a server. *)

open Scripted_server

let get ?(url = url) client = Client.get client url
let three_addresses = [ "server.test", [ "2001:db8::1"; "2001:db8::2"; "192.0.2.1" ] ]
let attempts = Alcotest.(list (triple (float 0.001) string int))

let every_address () =
  run ~names:three_addresses ~reach:(fun _ _ -> refuse ()) (always hello) @@ fun client server ->
  (match get client ~url:"http://server.test:81/" with
   | Error { reason = Cannot_connect _; sent = false } -> ()
   | Error e -> Alcotest.fail (Client.Error.to_string e)
   | Ok _ -> Alcotest.fail "a response from nobody");
  Alcotest.check attempts "both families in turn, without waiting"
    [ 0., "2001:db8::1", 81; 0., "192.0.2.1", 81; 0., "2001:db8::2", 81 ]
    server.attempts

let a_family_that_does_not_work () =
  let reach _ address = if String.contains address ':' then ignore_it () in
  run ~names:three_addresses ~reach (always hello) @@ fun client server ->
  check_hello "over the other one" (get client);
  Alcotest.check attempts "a quarter of a second later"
    [ 0., "2001:db8::1", 80; 0.25, "192.0.2.1", 80 ]
    server.attempts

(* Both connections are there at the same moment. *)
let the_other_one_is_closed () =
  let reach (t : t) address = t.sleep (if address = "192.0.2.1" then 0.05 else 0.3) in
  run ~names:three_addresses ~reach (always hello) @@ fun client server ->
  check_hello "over one of them" (get client);
  settle ();
  check_int "one is open" 1 (count_open server);
  check_hello "and used again" (get client);
  check_int "no request on the other" 2 (List.fold_left (fun n c -> n + count_requests c) 0 server.connections)

let no_address () =
  run (always hello) (fun client server ->
    check_outcome "an unknown name" (failed ~sent:false Unknown_host)
      (get client ~url:"http://nobody.test/");
    Alcotest.(check (list string)) "it was looked up" [ "nobody.test" ] server.lookups);
  let never (t : t) _ = t.sleep 1000. in
  let check name ?look_up ?reach () =
    run ?look_up ?reach (always hello) @@ fun client server ->
    check_outcome name (failed ~sent:false (Timed_out Connect)) (get client);
    check_limit name 10. (server.now ())
  in
  check "nobody knows the address" ~look_up:never ();
  check "nobody answers at the address" ~reach:never ()

let allowed_addresses () =
  let names = [ "server.test", [ "10.0.0.1"; "192.0.2.1" ]; "inside.test", [ "10.0.0.1" ] ] in
  let allow address = not (String.starts_with ~prefix:"10." (address_to_string address)) in
  let away = serve (fun c _ -> respond c ~status:"302 Found" ~headers:[ "Location", "http://inside.test/" ] "") in
  run ~names ~allow (in_turn [ always hello; away ]) @@ fun client server ->
  let forbidden name result = check_outcome name (failed ~sent:false Forbidden_address) result in
  check_hello "one of two" (get client);
  forbidden "the only one" (get client ~url:"http://inside.test/");
  forbidden "an address in the URL" (get client ~url:"http://10.0.0.1/");
  check_outcome "behind a redirect" (failed Forbidden_address)
    (Client.get client "http://server.test:81/" ~redirects:1);
  Alcotest.(check (list string)) "where the client has been" [ "192.0.2.1"; "192.0.2.1" ]
    (List.map (fun (_, address, _) -> address) server.attempts)

let allow_raises () =
  run ~allow:(fun _ -> raise Exit) (always hello) @@ fun client _ ->
  Alcotest.check_raises "it reaches the caller" Exit (fun () -> ignore (get client))

let tests =
  [
    Alcotest.test_case "every address is tried" `Quick every_address;
    Alcotest.test_case "a family that does not work" `Quick a_family_that_does_not_work;
    Alcotest.test_case "two connections at a time" `Quick the_other_one_is_closed;
    Alcotest.test_case "no address" `Quick no_address;
    Alcotest.test_case "allowed addresses" `Quick allowed_addresses;
    Alcotest.test_case "the program's own check raises" `Quick allow_raises;
  ]
