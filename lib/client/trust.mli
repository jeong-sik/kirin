(** Who vouches for a server.

    The certificate of an [https] server is always checked: it has to be for the host of
    the URL, whether that is a name or an IP address, it has to be valid today, and an
    authority has to have signed it. Nothing turns this off. A server with a certificate
    of your own needs its authority here. *)

type t

(** The authorities that the operating system trusts. They are read for the first
    connection that needs them, and kept until the client ends. When they cannot be read,
    the next connection tries it again.

    To find them this runs the program [uname], and on macOS [security] as well. In a
    container that does not have [uname], or that has no authorities where Linux
    distributions keep them, the environment variable [SSL_CERT_FILE] says which file to
    read. Nothing can stop the reading: a request waits for it no longer than its limits
    say, but the end of the client waits until it is over. *)
val system : t

(** [only pem] trusts the authorities in [pem], and no others. [pem] is what is in the
    file: one or more certificates, each between [-----BEGIN CERTIFICATE-----] and
    [-----END CERTIFICATE-----].

    These have to be authorities. The certificate of a server does not vouch for
    another one, and not for itself either, unless it says that it is an authority. An
    [Error] says what is wrong. *)
val only : string -> (t, string) result

(** [system_and pem] trusts these authorities next to {!system}. *)
val system_and : string -> (t, string) result

(** {1 For the connection} *)

(** [authorities t] are their certificates. It can take long, and cannot be cancelled. *)
val authorities : t -> (X509.Certificate.t list, string) result
