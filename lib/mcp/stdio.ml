(* As much as a server over HTTP takes. *)
let longest_line = Kirin_http.Limits.default.body_size

type line = Line of string | Too_long | End

(* The rest of a line that does not fit into the buffer. *)
let skip_line input =
  Eio.Buf_read.skip_while (fun c -> c <> '\n') input;
  match Eio.Buf_read.any_char input with
  | _ -> Too_long
  | exception End_of_file -> End

let next_line input =
  match Eio.Buf_read.line input with
  | line -> Line line
  | exception End_of_file -> End
  | exception Eio.Buf_read.Buffer_limit_exceeded -> skip_line input

let ( let* ) = Result.bind

(* A request that names a revision stands for itself. *)
let era_of params =
  if Revision.is_named params then
    let* name = Revision.named params in
    let* () = Revision.check name params in
    Ok Revision.Modern
  else Ok Revision.Legacy

let serve ?(on_finished = ignore) ~principal ~stdin ~stdout server =
  let input = Eio.Buf_read.of_flow stdin ~max_size:longest_line in
  let turn = Eio.Mutex.create () in
  let send json =
    let line = Yojson.Safe.to_string json ^ "\n" in
    (* A line that has begun is finished, even when its call is cancelled. *)
    Eio.Mutex.use_rw ~protect:true turn (fun () -> Eio.Flow.copy_string line stdout)
  in
  let input_ended, end_input = Eio.Promise.create () in
  (* For the functions of the application: when the input ends, they are cancelled.
     An answer that is there by then still goes out. *)
  let until_the_end fn =
    Eio.Fiber.first
      (fun () -> Some (fn ()))
      (fun () -> Eio.Promise.await input_ended; None)
  in
  let request id meth params =
    let watch = Watch.start on_finished principal meth params in
    let reply (era : Revision.era) ~report : Jsonrpc.reply =
      match era with
      | Legacy when String.equal meth "initialize" -> Server.initialize server watch params
      | Legacy | Modern -> (
        match Server.answer server watch era meth params with
        | Unknown_method error -> Error error
        | At_once reply -> reply
        | Work work -> work ~report)
    in
    match era_of params with
    | Error error -> send (Jsonrpc.failure (Some id) (Watch.refuse watch error))
    | Ok era ->
      Eio.Switch.run @@ fun sw ->
      (* One fiber for all of it. When a call goes from one fiber to the next, somebody
         can cancel it in between, and nobody would hear of it. *)
      let running =
        Running.start ~fork:(fun fn -> Eio.Fiber.fork_promise ~sw fn) id params (fun ~report ->
          until_the_end (fun () -> reply era ~report))
      in
      Running.pass_on running send (Running.next running)
  in
  let calls = Calls.create () in
  Eio.Switch.run @@ fun sw ->
  let receive line =
    match Jsonrpc.read line with
    | Error (id, error) -> send (Jsonrpc.failure id error)
    | Ok (Notification { meth = "notifications/cancelled"; params }) -> Calls.cancel calls () params
    | Ok (Notification _) -> ()
    | Ok (Request { id; meth; params }) ->
      (* In a fiber of its own, since to choose a server may take time, too. When the
         client cancels a request, nothing more is sent. *)
      Eio.Fiber.fork ~sw (fun () ->
        ignore (Calls.run calls () id (fun () -> request id meth params) : unit option))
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
