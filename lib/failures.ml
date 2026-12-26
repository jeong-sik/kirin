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
