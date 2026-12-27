(** The network of a test: who is where, and the connections between them. *)

type address = Eio.Net.Ipaddr.v4v6

type t

val create : sw:Eio.Switch.t -> Event_loop.time -> t
val switch : t -> Eio.Switch.t
val time : t -> Event_loop.time

(** [seen_from address t] is [t] for clients that are at [address]. *)
val seen_from : address -> t -> t

(** The certificate of the {!Authority} of this network. *)
val authority : t -> X509.Certificate.t

(** {1 Servers} *)

type listening_socket = [ `Generic ] Eio.Net.listening_socket_ty Eio.Resource.t

(** [serve t url ~address ~grace run] puts a server at the scheme, the host and the port of
    [url]. [run ~tls ~stop socket] does its work: it accepts the clients from [socket], and
    returns when [stop] is there and nothing is left to do. What still runs [grace] seconds
    after [stop] is cancelled. [tls] is there if the scheme asks for it.
    @raise Invalid_argument if somebody is there. *)
val serve :
  t ->
  Kirin_client.Url.t ->
  address:address option ->
  grace:float ->
  (tls:Kirin_http.Secure.t option -> stop:unit Eio.Promise.t -> listening_socket -> unit) ->
  unit

(** [stop t url] is {!Kirin_testing.stop}, and [false] if nobody is there. *)
val stop : t -> Kirin_client.Url.t -> bool

(** {1 Clients} *)

(** For {!Kirin_client.create}. *)
val network : t -> Kirin_client.Network.t

(** [arrive t url socket] makes [socket] the end of the server on a new connection to
    [url]. It is [false] when nobody is there. *)
val arrive : t -> Kirin_client.Url.t -> Wire.socket -> bool
