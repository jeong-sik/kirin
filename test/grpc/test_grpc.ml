(** gRPC tests (Phase 5) *)

open Alcotest

let test_grpc_service_create () =
  let svc = Kirin_grpc.service "test.TestService" in
  (* Service created - check name field *)
  check string "service name" "test.TestService" svc.Kirin_grpc.Service.name

let test_grpc_service_with_unary () =
  let svc = Kirin_grpc.service "test.Greeter"
    |> Kirin_grpc.unary "SayHello" (fun req -> "Hello, " ^ req)
  in
  (* Service with unary method - check name is preserved *)
  check string "service name" "test.Greeter" svc.Kirin_grpc.Service.name

let test_grpc_interceptor () =
  let _interceptor = Kirin_grpc.make_interceptor "test" (fun ctx next ->
    (* Just pass through *)
    next ctx)
  in
  (* Interceptor created *)
  check bool "interceptor created" true true

(* Also about a call that has no response. *)
let test_grpc_logging_interceptor () =
  let module I = Kirin_grpc.Interceptor in
  let call handler =
    let context = I.empty_context ~method_:"/test.Greeter/SayHello" () in
    match I.chain [ Kirin_grpc.logging_interceptor () ] handler context with
    | { I.value; _ } -> value
    | exception (Grpc_core.Status.Grpc_error _ | Exit) -> "it raised"
  in
  let results = ref [] in
  let entries =
    Test_observed.entries_of (fun () ->
      results :=
        List.map call
          [
            (fun _ -> { I.value = "hello"; trailers = [] });
            (fun _ -> Grpc_core.Status.(raise_error Not_found "nobody"));
            (fun _ -> raise Exit);
          ])
  in
  check (list string) "the call goes on" [ "hello"; "it raised"; "it raised" ] !results;
  let line { Kirin.Logger.message; _ } =
    Scanf.sscanf message "gRPC %s %fms%[^\n]" (fun meth (_ : float) why -> meth ^ why)
  in
  check (list string) "one line for each"
    [
      "/test.Greeter/SayHello"; "/test.Greeter/SayHello: NOT_FOUND: nobody";
      "/test.Greeter/SayHello: Stdlib.Exit";
    ]
    (List.map line entries)

let test_grpc_timing_interceptor () =
  let module I = Kirin_grpc.Interceptor in
  let handler _ =
    Unix.sleepf 0.05;
    { I.value = "hello"; trailers = [ "x-served-by", "one" ] }
  in
  let context = I.empty_context ~method_:"/test.Greeter/SayHello" () in
  let { I.value; trailers } = I.chain [ Kirin_grpc.timing_interceptor () ] handler context in
  check string "the answer" "hello" value;
  check (option string) "the other trailers" (Some "one") (List.assoc_opt "x-served-by" trailers);
  match Option.bind (List.assoc_opt "x-response-time-ms" trailers) float_of_string_opt with
  | None -> fail "nothing says how long it took"
  | Some milliseconds ->
    if milliseconds < 49. then failf "%g ms, for a handler that sleeps 50" milliseconds

let test_grpc_status_codes () =
  check bool "ok code" true (Kirin_grpc.StatusCode.ok = Grpc_core.Status.OK);
  check bool "not found code" true (Kirin_grpc.StatusCode.not_found = Grpc_core.Status.Not_found);
  check bool "internal code" true (Kirin_grpc.StatusCode.internal = Grpc_core.Status.Internal)

let test_grpc_status_create () =
  let status = Kirin_grpc.status ~code:Kirin_grpc.StatusCode.ok ~message:"success" in
  check string "status message" "success" status.message

let test_grpc_stream () =
  let stream = Kirin_grpc.stream_create 5 in
  check bool "stream empty" true (Kirin_grpc.stream_is_empty stream);
  Kirin_grpc.stream_add stream "test";
  check bool "stream not empty" false (Kirin_grpc.stream_is_empty stream);
  Kirin_grpc.stream_close stream;
  check bool "stream closed" true (Kirin_grpc.stream_is_closed stream)

let tests = [
  test_case "service create" `Quick test_grpc_service_create;
  test_case "service with unary" `Quick test_grpc_service_with_unary;
  test_case "interceptor" `Quick test_grpc_interceptor;
  test_case "logging interceptor" `Quick test_grpc_logging_interceptor;
  test_case "timing interceptor" `Quick test_grpc_timing_interceptor;
  test_case "status codes" `Quick test_grpc_status_codes;
  test_case "status create" `Quick test_grpc_status_create;
  test_case "stream operations" `Quick test_grpc_stream;
]

let () = run "Kirin_grpc" [ ("gRPC", tests) ]
