(* As much as a server over HTTP takes. *)
let longest_line = Kirin_http.Limits.default.body_size

type line = Line of string | Too_long | End

let rec next_line input =
  match Eio.Buf_read.line input with
  | line -> Line line
  | exception End_of_file -> End
  | exception Eio.Buf_read.Buffer_limit_exceeded -> skip_line input

(* The rest of a line that does not fit into the buffer. *)
and skip_line input =
  Eio.Buf_read.skip_while (fun c -> c <> '\n') input;
  match Eio.Buf_read.any_char input with
  | _ -> Too_long
  | exception End_of_file -> End

let serve ~principal ~stdin ~stdout server =
  let input = Eio.Buf_read.of_flow stdin ~max_size:longest_line in
  let turn = Eio.Mutex.create () in
  let send json =
    let line = Yojson.Safe.to_string json ^ "\n" in
    (* A line that has begun is finished, even when its call is cancelled. *)
    Eio.Mutex.use_rw ~protect:true turn (fun () -> Eio.Flow.copy_string line stdout)
  in
  let calls = Calls.create () in
  let input_ended, end_input = Eio.Promise.create () in
  Eio.Switch.run @@ fun sw ->
  let run id params work =
    (* When the input ends, only the work is cancelled: an answer that is there
       still goes out. When the client cancels a call, nothing more is sent. *)
    let work call =
      Eio.Fiber.first
        (fun () -> Some (work call))
        (fun () -> Eio.Promise.await input_ended; None)
    in
    let call () =
      Eio.Switch.run @@ fun sw ->
      let running =
        Running.start ~fork:(fun fn -> Eio.Fiber.fork_promise ~sw fn) ~principal id params work
      in
      Running.pass_on running send (Running.next running)
    in
    Eio.Fiber.fork ~sw (fun () -> ignore (Calls.run calls id call : unit option))
  in
  let answer era id meth params =
    match Server.answer server era meth params with
    | Unknown_method ->
      send (Jsonrpc.failure (Some id) (Jsonrpc.error Method_not_found ("Unknown method: " ^ meth)))
    | At_once reply -> send (Jsonrpc.response id reply)
    | Work work -> run id params work
  in
  let receive line =
    match Jsonrpc.read line with
    | Error (id, error) -> send (Jsonrpc.failure id error)
    | Ok (Notification { meth = "notifications/cancelled"; params }) -> Calls.cancel calls params
    | Ok (Notification _) -> ()
    | Ok (Request { id; meth; params }) when Revision.is_named params ->
      (match Result.bind (Revision.named params) (fun name -> Revision.check name params) with
       | Ok () -> answer Modern id meth params
       | Error error -> send (Jsonrpc.failure (Some id) error))
    | Ok (Request { id; meth = "initialize"; params }) ->
      send (Jsonrpc.response id (Server.initialize server params))
    | Ok (Request { id; meth; params }) -> answer Legacy id meth params
  in
  let rec go_on () =
    match next_line input with
    | Line line -> receive line; go_on ()
    | Too_long ->
      send (Jsonrpc.failure None (Jsonrpc.error Invalid_request "Invalid request: the line is too long"));
      go_on ()
    | End -> Eio.Promise.resolve end_input ()
  in
  go_on ()
