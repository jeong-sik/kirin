(** What a server shows to prove who it is: a certificate, those of who has signed
    it, and the private key that belongs to it.

    {[
      let certificate =
        Certificate.load ~chain:"/etc/ssl/example.com/fullchain.pem"
          ~key:"/etc/ssl/example.com/privkey.pem"
    ]}

    Certificates are renewed while a server runs. {!watch} notices it, so nobody
    has to restart the server for that. *)

(** It may be used by several domains. *)
type t

type error =
  | Unreadable of { file : string; reason : string }
  | Invalid of { file : string; reason : string }
      (** What is in the file is something else. *)
  | Unusable of string
      (** Each file is fine, but the key is that of another certificate, for
          example, or the certificates do not lead from the first to the last one. *)
  | Unwritable of { file : string; reason : string }
  | Ended of Ptime.t
      (** This certificate is over since then, and clients refuse it. Nobody has
          renewed it. *)

val pp_error : Format.formatter -> error -> unit

(** [load ~chain ~key] reads two files in the PEM format. In [chain] the
    certificate of the server comes first, then the one of who has signed it, and
    so on. The one at the top, which clients know already, can be left out. The
    others cannot: a browser may find a missing one by itself, but other clients
    then refuse the server. Clients get them in the order of the file, which is not
    checked any further. *)
val load : chain:string -> key:string -> (t, error) result

(** [generate names] makes a key and a certificate for these host names and IP
    addresses, valid for a year. This is for development, and for a server whose
    clients are known: it makes an authority of its own to sign the certificate, so
    clients refuse it unless they were told to trust this authority.

    The key of the authority is thrown away at once. So nobody can sign another
    certificate with it, and a client that trusts it trusts this one server.

    With [directory] everything is kept there, and used again after a restart:
    - [kirin-certificate.pem], for the server;
    - [kirin-key.pem], its key, which only the owner can read;
    - [kirin-authority.pem], what clients have to trust.

    They are replaced when they cannot be used, when the certificate lacks one of
    the names, and in its last thirty days. Clients have to be told again then. If
    that fails in these thirty days, the old ones go on. The directory is made when
    it is missing, but not the one above it.

    Several programs may use one directory for the same names. The first one makes
    the files, and the others find them: [kirin.lock] keeps them apart.

    [now] is the time of the system, if it is not given.
    @raise Invalid_argument without names, and for one that is neither a host
    name nor an address. *)
val generate : ?now:Ptime.t -> ?directory:string -> string list -> (t, error) result

(** The certificates and the key. The first certificate is that of the server. After
    {!generate} the last one is the authority. *)
val current : t -> X509.Certificate.t list * X509.Private_key.t

(** When the certificate of the server ends. *)
val valid_until : t -> Ptime.t

(** [watch t ~clock ~on_problem] keeps {!current} up to date until it is
    cancelled, so it needs a fiber of its own:
    {[
      Eio.Fiber.fork_daemon ~sw (fun () -> Certificate.watch certificate ~clock ~on_problem)
    ]}

    Once a minute it looks at the files of {!load}, and takes them when they have
    changed. When the new ones cannot be used, the old ones go on, and
    [on_problem] hears why, once for each change. So the two files need not be
    replaced at the same moment. Files that cannot be read are tried again.

    A certificate of {!generate} is made anew thirty days before its end, unless
    another program has done that in the same directory. It is kept there first, and
    shown when that has worked.

    When the certificate has {!Ended}, [on_problem] hears that as well. *)
val watch : t -> clock:_ Eio.Time.clock -> on_problem:(error -> unit) -> 'a
