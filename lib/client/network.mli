(** How a client reaches servers.

    A program gives its own to {!Kirin_client.create} when the servers are not where
    the operating system would look for them: behind a Unix socket, or in a test. *)

type flow = Eio.Flow.two_way_ty Eio.Resource.t

type t = {
  look_up : string -> Eio.Net.Ipaddr.v4v6 list;
      (** The addresses of a name, the one to try first at the beginning. [[]] when
          there is none. *)
  connect : sw:Eio.Switch.t -> Eio.Net.Ipaddr.v4v6 -> int -> flow;
      (** [connect ~sw address port] is a connection that is closed when [sw] ends. It
          raises an exception, such as [Eio.Io], when there is none. *)
}

(** What the operating system says and does. *)
val system : _ Eio.Net.t -> t
