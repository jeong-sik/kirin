(* Pages and a gRPC service in one program, each with a port of its own.

   dune exec examples/grpc_hello/main.exe
   curl http://127.0.0.1:8000/hello/World

   The service is at 127.0.0.1:50051. Its messages are plain text: a program that talks to
   others takes a library for Protocol Buffers, such as ocaml-protoc, to read and write
   them. *)

let greeting name = Printf.sprintf "Hello, %s!" name

let greeter =
  Kirin_grpc.(
    service "helloworld.Greeter"
    |> unary "SayHello" greeting
    |> server_streaming "SayHelloStream" (fun name ->
         let stream = stream_create 3 in
         for i = 1 to 3 do
           stream_add stream (Printf.sprintf "%d: %s" i (greeting name))
         done;
         stream_close stream;
         stream))

let grpc =
  Kirin_grpc.(
    grpc_server ()
    |> add_service greeter
    |> with_interceptor (logging_interceptor ())
    |> with_interceptor (timing_interceptor ()))

let pages =
  Kirin.router
    [ Kirin.get "/hello/:name" (fun req -> Kirin.text (greeting (Kirin.param "name" req))) ]

let () =
  Eio_main.run @@ fun env ->
  (* A signal stops the pages, and then the service has to stop too. *)
  Eio.Fiber.first
    (fun () -> Eio.Switch.run (fun sw -> Kirin.run ~sw ~env ~port:8000 pages))
    (fun () -> Eio.Switch.run (fun sw -> Kirin_grpc.Server.serve ~sw ~env grpc))
