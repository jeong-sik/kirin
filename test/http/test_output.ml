module Output = Kirin_http.Output

(* How a write ends that has waited for the client and is cancelled. *)
type ending =
  | Cancelled
  | Broken  (* the connection breaks in the same moment, and the backend raises that *)
  | Kept  (* TLS has encrypted the text and keeps it, so for the caller it is written *)

let endings = [ "cancelled", Cancelled; "broken", Broken; "kept", Kept ]

(* Takes [room] bytes, and nothing after them. *)
module Client = struct
  type t = { mutable room : int; ending : ending }

  let single_write t buffers =
    let length = Cstruct.lenv buffers in
    if t.room > 0 then begin
      let n = min t.room length in
      t.room <- t.room - n;
      n
    end
    else
      try Eio.Fiber.await_cancel ()
      with Eio.Cancel.Cancelled _ as exn -> (
        match t.ending with
        | Cancelled -> raise exn
        | Broken -> raise (Eio.Net.err (Connection_reset Eio_mock.Simulated_failure))
        | Kept -> length)

  let copy t ~src = Eio.Flow.Pi.simple_copy ~single_write t ~src
end

let sink =
  let ops = Eio.Flow.Pi.sink (module Client) in
  fun client -> Eio.Resource.T (client, ops)

let limit = 10.
let room = 1000

(* [fn] for each [ending], with a client that has [room]. *)
let each fn () =
  List.iter
    (fun (name, ending) ->
      Test_timers.with_timers @@ fun ~now ~sleep timers ->
      let client = sink { Client.room; ending } in
      fn ~name ~ending ~now ~sleep
        (Output.create ~timers ~slices:(Output.slices ()) ~limit client))
    endings

let show failure = Fmt.str "%a" Output.pp_failure failure

let outcome write =
  match write () with
  | n -> Fmt.str "took %d bytes" n
  | exception Eio.Cancel.Cancelled _ -> "cancelled"
  | exception Output.Failed failure -> show failure

let send output pieces () = Output.send output pieces; String.length (String.concat "" pieces)
let write output n () = Output.write output [ Cstruct.create n ]

(* The two ways to send something that belongs together. *)
let pieces output = send output [ "head"; String.make 5000 'x' ]
let a_slice output () = Output.send_slice output ~room:5000 (fun _ -> 5000); 5000

let check_left name output expected =
  Alcotest.(check (option string)) (name ^ ": what is left behind") expected
    (Option.map show (Output.failure output))

let stalled = "the client took no data for too long"

let no_room long =
  each @@ fun ~name ~ending:_ ~now ~sleep:_ output ->
  let in_time fn = Test_timers.timed ~now name limit (fun () -> outcome fn) in
  Alcotest.(check string) name stalled (in_time (long output));
  check_left name output (Some stalled);
  Alcotest.(check string) (name ^ ": the next one") stalled (outcome (send output [ "more" ]))

let no_room_for_one_write =
  each @@ fun ~name ~ending:_ ~now ~sleep:_ output ->
  Alcotest.(check string) name "took 1000 bytes" (outcome (write output 5000));
  Alcotest.(check string) name stalled
    (Test_timers.timed ~now name limit (fun () -> outcome (write output 5000)));
  check_left name output (Some stalled)

(* What [fn] did until it was cancelled after two seconds. *)
let interrupted ~sleep fn =
  let result = ref "not begun" in
  Eio.Fiber.first (fun () -> result := outcome fn) (fun () -> sleep 2.);
  !result

(* Nobody can say what the client has got, so nothing can follow. *)
let a_send_is_cancelled long =
  each @@ fun ~name ~ending:_ ~now:_ ~sleep output ->
  Alcotest.(check string) name "cancelled" (interrupted ~sleep (long output));
  let halfway = "an earlier send was cancelled halfway" in
  check_left name output (Some halfway);
  Alcotest.(check string) (name ^ ": the next one") halfway (outcome (send output [ "more" ]))

(* One write has done nothing, or says how much. *)
let a_write_is_cancelled =
  each @@ fun ~name ~ending ~now:_ ~sleep output ->
  let expected =
    match ending with Cancelled | Broken -> "cancelled" | Kept -> "took 5000 bytes"
  in
  ignore (outcome (write output room));
  Alcotest.(check string) name expected (interrupted ~sleep (write output 5000));
  check_left name output None

(* Also when it has nothing to send: it would use the slices of this domain. *)
let another_domain =
  each @@ fun ~name ~ending:_ ~now:_ ~sleep:_ output ->
  let said pieces =
    Domain.join
      (Domain.spawn (fun () ->
         match outcome (send output pieces) with
         | outcome -> outcome
         | exception Invalid_argument _ -> "refused"))
  in
  Alcotest.(check (list string)) name [ "refused"; "refused" ] [ said [ "text" ]; said [] ]

let case name fn = Alcotest.test_case name `Quick fn

let tests =
  [
    case "a client that takes nothing more" (no_room pieces);
    case "the same for a slice" (no_room a_slice);
    case "the same for a single write" no_room_for_one_write;
    case "a send is cancelled" (a_send_is_cancelled pieces);
    case "a slice is cancelled" (a_send_is_cancelled a_slice);
    case "a single write is cancelled" a_write_is_cancelled;
    case "another domain" another_domain;
  ]
