type agreed = {
  flow : Eio.Flow.two_way_ty Eio.Resource.t;
  protocol : string option;
}

type failure =
  | Not_secure
  | Ended
  | Too_slow
  | Refused of string

let pp_failure ppf = function
  | Not_secure -> Format.pp_print_string ppf "the client does not speak TLS"
  | Ended -> Format.pp_print_string ppf "the client left during the handshake"
  | Too_slow -> Format.pp_print_string ppf "the handshake took too long"
  | Refused why -> Format.pp_print_string ppf why

type t = {
  agree :
    protocols:string list ->
    Eio.Flow.two_way_ty Eio.Resource.t ->
    (agreed, failure) result;
  watch : clock:float Eio.Time.clock_ty Eio.Resource.t -> on_problem:(string -> unit) -> unit;
}
