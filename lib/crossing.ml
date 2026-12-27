(* [streamed] belongs to the domain that calls this. *)
let write_there calls ~timers write (streamed : Response.streamed) =
  Calls.with_here @@ fun back ->
  Calls.run calls @@ fun () ->
  let has_ended = ref false in
  let there fn =
    if !has_ended then Kirin_http.Response.too_late_to_send ();
    Calls.run back fn
  in
  let send text = there (fun () -> streamed.send text)
  and await_turn () = there streamed.await_turn in
  Fun.protect
    (fun () -> write { streamed with send; await_turn; timers = timers streamed.timers })
    ~finally:(fun () -> has_ended := true)

let from calls ~timers (response : Response.t) =
  match response.body with
  | String _ | Problem _ -> response
  | Stream { length; write } ->
    { response with body = Stream { length; write = write_there calls ~timers write } }
  | Upgrade _ ->
    invalid_arg
      "Kirin.Owner.handler: a connection cannot be taken over in another domain than its own. \
       Keep this route out of here, and call Kirin.Owner.run for what it needs."
