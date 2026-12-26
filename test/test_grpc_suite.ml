(** gRPC tests (Phase 5) *)

open Alcotest

let test_grpc_service_create () =
  let svc = Kirin.Grpc.service "test.TestService" in
  (* Service created - check name field *)
  check string "service name" "test.TestService" svc.Kirin.Grpc.Service.name

let test_grpc_service_with_unary () =
  let svc = Kirin.Grpc.service "test.Greeter"
    |> Kirin.Grpc.unary "SayHello" (fun req -> "Hello, " ^ req)
  in
  (* Service with unary method - check name is preserved *)
  check string "service name" "test.Greeter" svc.Kirin.Grpc.Service.name

let test_grpc_interceptor () =
  let _interceptor = Kirin.Grpc.make_interceptor "test" (fun ctx next ->
    (* Just pass through *)
    next ctx)
  in
  (* Interceptor created *)
  check bool "interceptor created" true true

(* Also about a call that has no response. *)
let test_grpc_logging_interceptor () =
  let module I = Kirin.Grpc.Interceptor in
  let call handler =
    let context = I.empty_context ~method_:"/test.Greeter/SayHello" () in
    match I.chain [ Kirin.Grpc.logging_interceptor () ] handler context with
    | { I.value; _ } -> value
    | exception (Grpc_core.Status.Grpc_error _ | Exit) -> "it raised"
  in
  let results = ref [] in
  let entries =
    Test_served.entries_of (fun () ->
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
  let _interceptor = Kirin.Grpc.timing_interceptor () in
  check bool "timing interceptor created" true true

let test_grpc_status_codes () =
  check bool "ok code" true (Kirin.Grpc.StatusCode.ok = Grpc_core.Status.OK);
  check bool "not found code" true (Kirin.Grpc.StatusCode.not_found = Grpc_core.Status.Not_found);
  check bool "internal code" true (Kirin.Grpc.StatusCode.internal = Grpc_core.Status.Internal)

let test_grpc_status_create () =
  let status = Kirin.Grpc.status ~code:Kirin.Grpc.StatusCode.ok ~message:"success" in
  check string "status message" "success" status.message

let test_grpc_stream () =
  let stream = Kirin.Grpc.stream_create 5 in
  check bool "stream empty" true (Kirin.Grpc.stream_is_empty stream);
  Kirin.Grpc.stream_add stream "test";
  check bool "stream not empty" false (Kirin.Grpc.stream_is_empty stream);
  Kirin.Grpc.stream_close stream;
  check bool "stream closed" true (Kirin.Grpc.stream_is_closed stream)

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
