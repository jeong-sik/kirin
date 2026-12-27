(** Streamed bodies: what their writer sends. How the server frames it, and what
    happens when the client is slow or gone, is in test_response_framing.ml. *)

open Alcotest
module Response = Kirin.Response

let sends what expected response =
  check string what expected (Response.body_to_string response)

let test_stream () =
  let response = Kirin.stream (fun send -> send "before"; send ""; send "after") in
  sends "the chunks, in order" "beforeafter" response;
  sends "each run produces the body again" "beforeafter" response

let test_headers () =
  let headers = [ "x-one", "1"; "x-two", "2"; "x-one", "3" ] in
  let response = Kirin.stream ~status:`Created ~headers ignore in
  check int "status" 201 (Response.status_code response);
  check (list (pair string string)) "headers, in order" headers
    (Http.Header.to_list (Response.headers response))

let test_refused () =
  check_raises "a negative length" (Invalid_argument "Response.stream: negative length -1")
    (fun () -> ignore (Kirin.stream ~length:(-1) ignore));
  match Kirin.stream ~headers:[ "x", "a\r\nb: c" ] ignore with
  | (_ : Response.t) -> fail "a header with a line break was accepted"
  | exception Invalid_argument _ -> ()

let test_flow () =
  let response =
    Response.stream_flow ~status:`Created ~headers:[ "x", "1" ] ~length:6 (fun sink ->
      Eio.Flow.copy_string "ab" sink;
      Eio.Flow.write sink [ Cstruct.of_string "c"; Cstruct.of_string "d" ];
      Eio.Flow.copy (Eio.Flow.string_source "ef") sink)
  in
  sends "what is written to the sink" "abcdef" response;
  check int "status" 201 (Response.status_code response);
  check (option string) "header" (Some "1") (Response.header "x" response);
  match Response.body response with
  | Stream { length; write = _ } -> check (option int) "length" (Some 6) length
  | String _ | Upgrade _ | Problem _ -> fail "not a stream"

(* A slow client takes long for each block, so there is no copy of more than one slice. *)
let test_long_buffer () =
  let long = String.init 200_000 (fun i -> Char.chr (i mod 251)) in
  let blocks =
    Stream_body.blocks
      (Response.stream_flow (fun sink ->
         Eio.Flow.write sink [ Cstruct.empty ];
         Eio.Flow.write sink [ Cstruct.empty; Cstruct.of_string long ]))
  in
  check bool "all of it" true (String.equal long (String.concat "" blocks));
  check bool "in slices" true (List.for_all (fun block -> String.length block <= 65536) blocks)

let () =
  let case name test = test_case name `Quick test in
  run "Streaming"
    [
      ( "bodies",
        [
          case "chunks" test_stream;
          case "status and headers" test_headers;
          case "refused" test_refused;
          case "a sink of Eio" test_flow;
          case "a long buffer" test_long_buffer;
        ] );
    ]
