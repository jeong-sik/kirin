(** The addresses of the hosts that the requests of a client go to.

    The operating system needs a thread to look up a name, and nothing can stop that. A name
    server that does not answer keeps it for many seconds, and the system does not give
    endless threads. So requests that want the same name at the same time wait for one
    look-up, and only so many names are looked up at the same time.

    The functions are for the domain of the client. *)

type t

(** [create fibers network] asks [network]. *)
val create : Fibers.t -> Network.t -> t

(** [look_up t name] is what [Network.look_up] says about [name]. Nothing is remembered: who
    comes later asks again.

    At most 64 names are looked up at the same time, in all clients together. The next one
    waits in line. When nobody wants it any more by then, it is not looked up.

    When the fiber is cancelled, the look-up goes on, and the others still get the answer.
    @raise exn what [Network.look_up] raises. All who wait get it. *)
val look_up : t -> string -> Eio.Net.Ipaddr.v4v6 list
