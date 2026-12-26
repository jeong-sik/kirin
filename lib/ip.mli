(** Addresses of the Internet, and ranges of them.

    @since 3.0.0
    @status stable *)

type t = Eio.Net.Ipaddr.v4v6

(** [parse text] is the address that [text] stands for, such as ["192.0.2.1"] or
    ["2001:db8::1"], and [None] for anything else. An IPv4 address that is written
    as one of IPv6, ["::ffff:192.0.2.1"], is the IPv4 address. ["010.0.0.1"] is
    none: some programs read it as [10.0.0.1], others as [8.0.0.1]. *)
val parse : string -> t option

val to_string : t -> string

(** [of_peer peer] is the address of a connection, and [None] when it goes over a
    Unix socket. It is an IPv4 address also when the server listens on ["::"] and
    the system gives it one of IPv6 for it. *)
val of_peer : Eio.Net.Sockaddr.stream -> t option

(** {1 Ranges} *)

type range

(** [range text] is all addresses that begin with the same bits: ["10.0.0.0/8"] are
    those from [10.0.0.0] to [10.255.255.255]. An address alone is a range too.
    @raise Invalid_argument if [text] is neither, and if the address has more bits
    than the range, as in ["10.1.2.3/8"]. *)
val range : string -> range

val is_in : range list -> t -> bool

(** [network ~bits ip] is the first address with the same first [bits] as [ip]: for
    64 bits that of ["2001:db8::1"] is ["2001:db8::"].
    @raise Invalid_argument if [ip] does not have so many. *)
val network : bits:int -> t -> t
