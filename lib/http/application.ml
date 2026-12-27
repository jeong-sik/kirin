type time = {
  set : float -> unit;
  inside : 'a. (time -> 'a) -> ('a, [ `Timeout ]) result;
}

let rec no_limit = { set = ignore; inside = (fun fn -> Ok (fn no_limit)) }

type request = {
  head : Head.t;
  target : Target.t;
  body : Body.t;
  peer : Eio.Net.Sockaddr.stream;
  is_secure : bool;
  time : time;
  fork : 'a. (unit -> 'a) -> 'a Eio.Promise.or_exn;
  timers : Timers.t option;
}

type failure =
  | Bad_head of Head.error
  | Bad_framing of Framing.error
  | Slow_head
  | Bad_body of Body.error
  | Slow_handler
  | Full of Load.full
  | Raised of exn * Printexc.raw_backtrace
  | Bad_response of string

exception Too_slow

let too_slow = "the handler took too long"

let () = Printexc.register_printer (function Too_slow -> Some too_slow | _ -> None)

let pp_failure ppf = function
  | Bad_head e -> Head.pp_error ppf e
  | Bad_framing e -> Framing.pp_error ppf e
  | Slow_head -> Format.pp_print_string ppf "the head of the request did not arrive in time"
  | Bad_body e -> Body.pp_error ppf e
  | Slow_handler -> Format.pp_print_string ppf too_slow
  | Full why -> Load.pp_full ppf why
  | Raised (exn, _) -> Format.pp_print_string ppf (Printexc.to_string exn)
  | Bad_response why -> Format.fprintf ppf "the response cannot be sent: %s" why

let failure_status : failure -> Http.Status.t = function
  | Bad_head e -> Head.error_status e
  | Bad_framing e -> Framing.error_status e
  | Slow_head -> `Request_timeout
  | Bad_body e -> Body.error_status e
  | Slow_handler -> `Gateway_timeout
  | Full _ -> `Service_unavailable
  | Raised _ | Bad_response _ -> `Internal_server_error

type trouble =
  | Writer_failed of failure
  | Upgraded_failed of failure
  | No_failure_response of failure

let pp_trouble ppf = function
  | Writer_failed failure | Upgraded_failed failure -> pp_failure ppf failure
  | No_failure_response failure ->
    Format.fprintf ppf "no response from on_failure: %a" pp_failure failure

type ending =
  | Whole
  | Cut
  | Stalled
  | Client_left
  | Stopped

type finished = {
  status : Http.Status.t option;
  sent : int;
  seconds : float;
  ending : ending;
}

type t = {
  respond : request -> Response.t;
  on_failure : Head.t option -> failure -> Response.t;
  amend : Response.t -> Response.t;
  report : Head.t option -> trouble -> unit;
  on_finished : Head.t option -> finished -> unit;
}
