(** TLS, for the connections to [https] URLs. *)

type t

(** [create fibers trust ~clock]: whether a certificate is valid today is a question for
    [clock]. *)
val create : Fibers.t -> Trust.t -> clock:_ Eio.Time.clock -> t

(** [start t host transport] agrees with the server on TLS 1.3 or 1.2, and checks that
    its certificate is for [host]. It waits for the server: whoever calls it sets the
    limit for the time. *)
val start : t -> Url.host -> Transport.t -> (Kirin_tls.Flow.t, Error.reason) result
