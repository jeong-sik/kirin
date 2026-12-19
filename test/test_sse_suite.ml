(** SSE (Server-Sent Events) tests *)

open Alcotest
open Test_helpers

let test_sse_encode_simple () =
  let evt = Kirin.sse_data "hello world" in
  let encoded = Kirin.sse_encode evt in
  check string "simple event" "data: hello world\n\n" encoded

let test_sse_encode_multiline () =
  let evt = Kirin.sse_data "line1\nline2\nline3" in
  let encoded = Kirin.sse_encode evt in
  check string "multiline event" "data: line1\ndata: line2\ndata: line3\n\n" encoded

let test_sse_encode_with_type () =
  let evt = Kirin.sse_event "message" "test payload" in
  let encoded = Kirin.sse_encode evt in
  check string "typed event" "event: message\ndata: test payload\n\n" encoded

let test_sse_encode_with_id () =
  let evt = Kirin.sse_data "data" |> Kirin.sse_with_id "evt-123" in
  let encoded = Kirin.sse_encode evt in
  check string "event with id" "data: data\nid: evt-123\n\n" encoded

let test_sse_encode_with_retry () =
  let evt = Kirin.sse_data "reconnect" |> Kirin.sse_with_retry 5000 in
  let encoded = Kirin.sse_encode evt in
  check string "event with retry" "data: reconnect\nretry: 5000\n\n" encoded

let test_sse_encode_full () =
  let evt = Kirin.sse_event "update" "new data"
    |> Kirin.sse_with_id "42"
    |> Kirin.sse_with_retry 3000 in
  let encoded = Kirin.sse_encode evt in
  check string "full event" "event: update\ndata: new data\nid: 42\nretry: 3000\n\n" encoded

let test_sse_response () =
  let events = [
    Kirin.sse_data "first";
    Kirin.sse_data "second";
  ] in
  let resp = Kirin.sse_response events in

  check (option string) "content-type" (Some "text/event-stream")
    (Kirin.Response.header "content-type" resp);
  check (option string) "cache-control" (Some "no-cache")
    (Kirin.Response.header "cache-control" resp);

  let body = response_body_to_string (Kirin.Response.body resp) in
  check bool "contains first" true (string_contains body "data: first");
  check bool "contains second" true (string_contains body "data: second")

let test_sse_ping () =
  let ping = Kirin.sse_ping in
  check string "ping format" ": ping\n\n" ping

(* SSE wire format is line-oriented and the HTML spec treats CR, LF, and
   CRLF as line breaks. A CR or LF in the [event] or [id] field would
   start a new field: a different event type, more data, a forged id.

   - [event], [event_typed] and [with_id] refuse CR/LF where the event is
     built, and [event] is a private record, so no event that [encode]
     cannot write exists
   - [data] is the only multi-line field, and splits on CR, LF, and CRLF *)

let raises_invalid_arg what f =
  match f () with
  | exception Invalid_argument _ -> ()
  | (_ : Kirin.Sse.event) -> failf "%s: expected Invalid_argument where the event is built" what

let test_event_type_refuses_line_breaks () =
  raises_invalid_arg "LF in event type" (fun () -> Kirin.sse_event "msg\ndata: takeover" "x");
  raises_invalid_arg "CR in event type" (fun () -> Kirin.sse_event "msg\rxxx" "x");
  raises_invalid_arg "LF in event_typed" (fun () ->
    Kirin.Sse.event_typed ~event_type:"msg\ndata: takeover" "x")

let test_id_refuses_line_breaks () =
  raises_invalid_arg "LF in id" (fun () -> Kirin.sse_data "d" |> Kirin.sse_with_id "1\ndata: forged");
  raises_invalid_arg "CR in id" (fun () -> Kirin.sse_data "d" |> Kirin.sse_with_id "1\revil")

(* A bad event used to reach every subscriber's queue and fail there, in
   each subscriber's encoder, ending every subscriber's response. It is
   now refused before the broadcast, and the subscribers keep running. *)
let test_bad_event_never_reaches_subscribers () =
  Eio_main.run @@ fun _env ->
  let b = Kirin.Sse.Broadcaster.create () in
  let subscribers = List.init 2 (fun _ -> snd (Kirin.Sse.Broadcaster.subscribe b)) in
  (match Kirin.Sse.Broadcaster.broadcast b (Kirin.sse_event "a\nb" "x") with
   | exception Invalid_argument _ -> ()
   | () -> fail "the bad event was broadcast");
  Kirin.Sse.Broadcaster.broadcast b (Kirin.sse_data "after");
  List.iteri
    (fun i stream ->
      check string (Printf.sprintf "subscriber %d gets the next event" i)
        "data: after\n\n" (Kirin.sse_encode (Eio.Stream.take stream));
      check int (Printf.sprintf "subscriber %d has nothing else" i) 0 (Eio.Stream.length stream))
    subscribers

let test_encode_data_splits_on_cr () =
  (* A standalone CR in [data] used to escape onto the wire and
     be treated as a line break by the receiver — same injection
     surface as a literal newline.  Pin that we now split on CR
     and emit two data rows. *)
  let evt = Kirin.sse_data "alpha\rbeta" in
  check string "CR splits data"
    "data: alpha\ndata: beta\n\n"
    (Kirin.sse_encode evt)

let test_encode_data_splits_on_crlf () =
  let evt = Kirin.sse_data "line1\r\nline2\r\nline3" in
  check string "CRLF is one break, not two"
    "data: line1\ndata: line2\ndata: line3\n\n"
    (Kirin.sse_encode evt)

let test_encode_event_safe_alphanumerics_unchanged () =
  (* Pin that ordinary event/id values still pass through — the
     validator is not over-eager. *)
  let evt =
    Kirin.sse_event "update" "payload"
    |> Kirin.sse_with_id "abc-123"
    |> Kirin.sse_with_retry 1500
  in
  check string "safe event"
    "event: update\ndata: payload\nid: abc-123\nretry: 1500\n\n"
    (Kirin.sse_encode evt)

let tests = [
  test_case "encode simple" `Quick test_sse_encode_simple;
  test_case "encode multiline" `Quick test_sse_encode_multiline;
  test_case "encode with type" `Quick test_sse_encode_with_type;
  test_case "encode with id" `Quick test_sse_encode_with_id;
  test_case "encode with retry" `Quick test_sse_encode_with_retry;
  test_case "encode full" `Quick test_sse_encode_full;
  test_case "response headers" `Quick test_sse_response;
  test_case "ping" `Quick test_sse_ping;
  test_case "event type refuses CR/LF where it is built" `Quick test_event_type_refuses_line_breaks;
  test_case "id refuses CR/LF where it is built" `Quick test_id_refuses_line_breaks;
  test_case "a bad event never reaches subscribers" `Quick test_bad_event_never_reaches_subscribers;
  test_case "encode data splits on CR" `Quick test_encode_data_splits_on_cr;
  test_case "encode data splits on CRLF" `Quick test_encode_data_splits_on_crlf;
  test_case "encode safe alphanumerics unchanged" `Quick test_encode_event_safe_alphanumerics_unchanged;
]
