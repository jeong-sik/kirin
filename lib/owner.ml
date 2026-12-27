module Timers = Kirin_http.Timers

type t = {
  calls : Calls.t;
  sw : Eio.Switch.t;
  (* For the requests whose handler runs here. Those of the server are for another domain.
     Only this one uses the field. *)
  mutable timers : Timers.t option;
}

exception Gone = Calls.Gone

let here ~sw = { calls = Calls.here ~sw; sw; timers = None }
let run t fn = Calls.run t.calls fn

let timers t of_connection =
  Option.map
    (fun of_connection ->
      match t.timers with
      | Some timers -> timers
      | None ->
        let timers = Timers.beside ~sw:t.sw of_connection in
        t.timers <- Some timers;
        timers)
    of_connection

(* [streamed] belongs to the domain that calls this. *)
let write_there t write (streamed : Response.streamed) =
  Calls.with_here @@ fun back ->
  run t @@ fun () ->
  write
    {
      streamed with
      send = (fun text -> Calls.run back (fun () -> streamed.send text));
      await_turn = (fun () -> Calls.run back streamed.await_turn);
      timers = timers t streamed.timers;
    }

let handler t handle req =
  if Calls.is_here t.calls then handle req
  else begin
    ignore (Request.body req : string);
    let response : Response.t =
      run t @@ fun () ->
      handle (Request.Private.moved ~to_:t.calls ~timers:(timers t (Request.timers req)) req)
    in
    match response.body with
    | String _ | Problem _ -> response
    | Stream { length; write } ->
      { response with body = Stream { length; write = write_there t write } }
    | Upgrade _ ->
      invalid_arg
        "Kirin.Owner.handler: a connection cannot be taken over in another domain than its own. \
         Keep this route out of here, and call Kirin.Owner.run for what it needs."
  end
