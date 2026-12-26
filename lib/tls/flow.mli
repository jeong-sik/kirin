(** A connection with TLS.

    {[
      match Flow.server config connection with
      | Ok tls -> talk (Flow.flow tls)
      | Error error -> Logger.warn "%a" Flow.pp_error error
    ]}

    [ocaml-tls] does the protocol. This is the part between it and Eio:

    - Several fibers may write, and one may read meanwhile. Records leave in
      the order in which they were encrypted, one after another.
    - A read or a write that is cancelled does no harm. The next one goes on
      where it was.
    - A read never waits for the other side to read, unless that side asks for
      many new keys and takes no answer.

    A flow belongs to the domain that has made it. *)

type t

(** Why both sides did not agree. *)
type error =
  | Not_tls  (** What came first is no TLS. It may be HTTP without it, for example. *)
  | Ended  (** The connection ended before the handshake was over. *)
  | Failed of Tls.Engine.failure
      (** One side has refused what the other one sent. A failure of the other
          side says only its name ([`Alert]). *)

val pp_error : Format.formatter -> error -> unit

(** [client config transport] begins TLS as a client, and waits until both
    sides have agreed. Whoever calls it sets the limit for the time.
    @raise Eio.Io when the transport fails. *)
val client : Tls.Config.client -> _ Eio.Flow.two_way -> (t, error) result

(** The same as a server. *)
val server : Tls.Config.server -> _ Eio.Flow.two_way -> (t, error) result

(** The other side broke the rules of TLS in the middle of the connection, or
    says that we did. *)
type Eio.Exn.err += E of Tls.Engine.failure

(** What is read and written inside of the connection.

    - Reading raises [End_of_file] when the other side has ended ({!ending}
      says how), and [Eio.Io (E _, _)] when it broke the rules.
    - A write returns when the transport has taken it. One that is cancelled after
      its bytes were encrypted returns as well: they are sent with the next
      write, and must not be written again.
    - [Eio.Flow.shutdown _ `Send] says goodbye to the other side ([close_notify])
      and ends the sending side of the transport. Like a write, this can wait
      for the other side. Reading goes on.

    The transport is closed by whoever has opened it. *)
val flow : t -> Eio.Flow.two_way_ty Eio.Resource.t

(** The protocol that both sides have agreed on (ALPN), if they spoke about it. *)
val protocol : t -> string option

(** What else they have agreed on: the version, the cipher, the name that the
    client has asked for, and the certificates. *)
val session : t -> Tls.Core.epoch_data

(** How the other side has ended, once reading has raised [End_of_file].

    [`Cut] means that it did not say goodbye. Somebody in between may have done
    that, so a text that is over when the connection ends may not be complete. *)
val ending : t -> [ `Goodbye | `Cut ] option
