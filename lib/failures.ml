module Connection = Kirin_http.Connection
module Head = Kirin_http.Head

let line meth path = Http.Method.to_string meth ^ " " ^ path
let line_of_request req = line (Request.meth req) (Request.path req)

let line_of_head = function
  | None -> "a request that could not be read"
  | Some { Head.meth; target = Resource target; _ } -> line meth target.path
  | Some { Head.meth; target = Whole_server; _ } -> line meth "*"

let with_backtrace exn backtrace =
  Printexc.to_string exn ^ "\n" ^ Printexc.raw_backtrace_to_string backtrace |> String.trim

let explain (failure : Connection.failure) =
  match failure with
  | Raised (exn, backtrace) -> with_backtrace exn backtrace
  | Bad_head _ | Bad_framing _ | Slow_head | Bad_body _ | Slow_handler | Bad_response _ ->
    Format.asprintf "%a" Connection.pp_failure failure

let response ~line (failure : Connection.failure) =
  let why = explain failure in
  let status = Connection.failure_status failure in
  match failure with
  | Raised _ | Bad_response _ ->
    Logger.error "Failed: %s: %s" line why;
    Response.problem status
  | Slow_handler ->
    Logger.warn "Too slow: %s: %s" line why;
    Response.problem status
  | Bad_head _ | Bad_framing _ | Slow_head | Bad_body _ ->
    Logger.info "Refused: %s: %s" line why;
    Response.problem status ~detail:why

exception Too_slow

let () =
  Printexc.register_printer (function
    | Too_slow -> Some "the handler took too long"
    | _ -> None)

let is_cancelled () =
  match Eio.Fiber.is_cancelled () with
  | is_cancelled -> is_cancelled
  (* A test may call a handler without an event loop. *)
  | exception Effect.Unhandled _ -> false

let on_exception req exn backtrace =
  response ~line:(line_of_request req) (Raised (exn, backtrace))

let make_answer req exn backtrace =
  let answer failure = response ~line:(line_of_request req) failure in
  match exn, Request.Private.on_exception req with
  | Kirin_http.Body.Failed error, _ -> answer (Bad_body error)
  | Too_slow, _ -> answer Slow_handler
  | Request.No_parameter _, _ when Option.is_none (Request.route req) ->
    Logger.info "Not found: %s: %s" (line_of_request req) (Printexc.to_string exn);
    Response.not_found ()
  | exn, None -> on_exception req exn backtrace
  | exn, Some ask_the_application -> (
      match ask_the_application exn backtrace with
      | response -> response
      | exception another ->
        let its_backtrace = Printexc.get_raw_backtrace () in
        if is_cancelled () then Printexc.raise_with_backtrace another its_backtrace;
        ignore (on_exception req exn backtrace : Response.t);
        on_exception req another its_backtrace)

let answer req exn backtrace =
  match Request.Private.failure req with
  | Some (same, response) when same == exn -> response
  | Some _ | None ->
    let response = make_answer req exn backtrace in
    Request.Private.set_failure (Some (exn, response)) req;
    response

let answered handler req =
  try handler req with
  | exn ->
    let backtrace = Printexc.get_raw_backtrace () in
    if is_cancelled () then Printexc.raise_with_backtrace exn backtrace
    else answer req exn backtrace
