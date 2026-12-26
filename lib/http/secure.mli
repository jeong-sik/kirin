(** TLS, as far as a server of HTTP has to know it. The library [kirin.tls] does it, so
    that a program without TLS does not carry the code. *)

(** A connection on which both sides have agreed. *)
type agreed = {
  flow : Eio.Flow.two_way_ty Eio.Resource.t;
      (** What they say from now on. [Eio.Flow.shutdown flow `Send] says goodbye. A client
          that hears no goodbye cannot know that it has got everything. *)
  protocol : string option;  (** What they are going to speak, if they talked about it. *)
}

type failure =
  | Not_secure  (** The client has begun with something else, such as HTTP without TLS. *)
  | Ended  (** The connection has ended before they agreed. *)
  | Too_slow
  | Refused of string  (** One side does not accept what the other one has said. *)

val pp_failure : Format.formatter -> failure -> unit

type t = {
  agree :
    protocols:string list ->
    Eio.Flow.two_way_ty Eio.Resource.t ->
    (agreed, failure) result;
      (** [agree ~protocols] is called once for many connections, and [agree ~protocols flow]
          for each of them. It waits until the client and this side have agreed, also on the
          first one of [protocols] that the client can do (ALPN, RFC 7301). Whoever calls it
          sets the limit for the time.
          @raise Eio.Io when [flow] fails. *)
  watch : clock:float Eio.Time.clock_ty Eio.Resource.t -> on_problem:(string -> unit) -> unit;
      (** Runs as long as the server, for example to look for a new certificate.
          [on_problem] gets what somebody has to know about. *)
}
