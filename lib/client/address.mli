(** Addresses that a URL from outside should not lead to.

    A program that opens the URLs of its users can be sent to a service that only its
    own machine or network can reach: a database, the metadata of a cloud. The name in
    the URL does not show it, and may have another address a moment later. So the
    place to check is between looking up the name and connecting, which is where
    [allow] of {!Kirin_client.create} is called. *)

(** [is_public address] is [true] for an address on the internet. It is [false] for
    this machine, for private and local networks, for multicast, and for the ranges
    that are reserved or are for documentation (the registries of special-purpose
    addresses of IANA). An IPv4 address inside an IPv6 one, as in [::ffff:10.0.0.1] and
    [64:ff9b::a00:1], counts as what it is. *)
val is_public : Eio.Net.Ipaddr.v4v6 -> bool
