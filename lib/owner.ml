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
  let create of_connection =
    if Option.is_none t.timers then t.timers <- Some (Timers.beside ~sw:t.sw of_connection)
  in
  if Option.is_none t.timers then
    (* They live as long as the owner, and must not keep what belongs to the first request. *)
    Option.iter (fun timers -> Calls.apart t.calls (fun () -> create timers)) of_connection;
  t.timers

(* [req] is that of the connection. *)
let elsewhere t handle req =
  ignore (Request.body req : string);
  let from_there = Crossing.from t.calls ~timers:(timers t) in
  match
    run t @@ fun () ->
    let timers = timers t (Request.timers req) in
    handle (Request.Private.moved ~sw:t.sw ~to_:t.calls ~timers req)
  with
  | response ->
    Request.Private.catch_up req;
    from_there response
  | exception exn ->
    let backtrace = Printexc.get_raw_backtrace () in
    Request.Private.catch_up req;
    (match Request.Private.failure req with
     (* The response to [exn] is there already, and goes the same way. *)
     | Some (same, response) when same == exn ->
       Request.Private.set_failure (Some (exn, from_there response)) req
     | Some _ | None -> ());
    Printexc.raise_with_backtrace exn backtrace

let handler t handle req =
  if Calls.is_here t.calls then handle req else elsewhere t handle req
