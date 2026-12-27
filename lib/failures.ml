module Application = Kirin_http.Application

let line_of_request req = Asked_for.line (Request.meth req) (Request.path req)

let explain (failure : Application.failure) =
  match failure with
  | Raised (exn, backtrace) -> (Printexc.to_string exn, Some backtrace)
  | Bad_head _ | Bad_framing _ | Slow_head | Bad_body _ | Slow_handler | Full _ | Bad_response _ ->
    (Format.asprintf "%a" Application.pp_failure failure, None)

(* By then those are cut that keep the memory full and read nothing. *)
let seconds_until_again = 5

let response ~line (failure : Application.failure) =
  let why, backtrace = explain failure in
  let status = Application.failure_status failure in
  match failure with
  | Raised _ | Bad_response _ ->
    Logger.error ?backtrace "Failed: %s: %s" line why;
    Response.problem status
  | Slow_handler ->
    Logger.warn "Too slow: %s: %s" line why;
    Response.problem status
  | Full _ ->
    Exchange.refused (Exchange.current ()) why;
    Response.problem status
      ~detail:"The server has too much to do at the moment. Try again in a few seconds."
    |> Response.set_header "retry-after" (string_of_int seconds_until_again)
  | Bad_head _ | Bad_framing _ | Slow_head | Bad_body _ ->
    Exchange.refused (Exchange.current ()) why;
    Response.problem status ~detail:why

exception Too_slow

let () =
  Printexc.register_printer (function
    | Too_slow -> Some "the handler took too long"
    | _ -> None)

(* A test may call a handler without an event loop. *)
let is_cancelled = With_or_without_eio.is_cancelled

let on_exception req exn backtrace =
  response ~line:(line_of_request req) (Raised (exn, backtrace))

let make_answer req exn backtrace =
  let answer failure = response ~line:(line_of_request req) failure in
  match exn, Request.Private.on_exception req with
  | Kirin_http.Body.Failed error, _ -> answer (Bad_body error)
  | Too_slow, _ -> answer Slow_handler
  | Request.No_parameter _, _ when Option.is_none (Request.route req) ->
    Exchange.refused (Exchange.current ()) (Printexc.to_string exn);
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
