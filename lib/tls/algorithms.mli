(** What kirin offers the other side of a connection, as a server and as a client.

    HTTP/2 allows all of these ciphers (RFC 9113 §9.2.2). A key exchange with finite fields
    (DHE) is not among them: a client can make a server compute a lot for it, and need not
    compute anything itself (CVE-2002-20001). *)

(** The one that costs this processor the least comes first. A server takes the first one
    that the client has as well. *)
val ciphers : Tls.Ciphersuite.ciphersuite list

val groups : Tls.Core.group list
