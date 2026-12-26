(** Who vouches for the [https] servers of a network: an authority that exists only
    there. *)

type t

val create : unit -> t

(** What a client has to trust. *)
val certificate : t -> X509.Certificate.t

(** [server t host] is what a server shows that is reached by the name or the address
    [host], and no other one. *)
val server : t -> string -> Tls.Config.server
