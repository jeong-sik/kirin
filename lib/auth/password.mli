(** Passwords stored as PBKDF2-HMAC-SHA256 hashes (RFC 8018), each with its
    own salt.

    {[
      let log_in user password =
        match Password.verify password user.password_hash with
        | Ok true ->
          if Password.needs_rehash user.password_hash then
            save_password_hash user (Password.hash password);
          welcome user
        | Ok false -> wrong_password ()
        | Error (`Malformed_hash | `Too_many_iterations _) -> ask_for_a_new_password user
    ]}

    The hash can only be computed while the password is there, so a login is
    the moment to replace one that {!needs_rehash} picks out. *)

val default_iterations : int
(** 600,000, which OWASP recommends for PBKDF2-HMAC-SHA256. *)

val max_iterations : int
(** 10,000,000: the most that {!hash} uses and {!verify} accepts, so that a
    damaged row in the database cannot keep a core busy for hours. *)

val hash : ?iterations:int -> string -> string
(** [hash password] is a text to store: the PHC string
    [$pbkdf2-sha256$i=600000,l=32$salt$hash], with salt and hash in Base64
    without padding. The salt is new for every call.
    @raise Invalid_argument unless [iterations] is between 1 and
    {!max_iterations}. *)

val verify :
  string -> string -> (bool, [ `Malformed_hash | `Too_many_iterations of int ]) result
(** [verify password stored] tells whether [stored] is a hash of [password].
    The iterations that [stored] names decide what the check costs. The length
    of the password does not change it.
    - [Error `Malformed_hash]: [stored] is no hash in a format that this module
      reads, for example because the database column cut it.
    - [Error (`Too_many_iterations n)]: [stored] asks for more than
      {!max_iterations}.

    Hashes that Kirin stored before 3.0, [$pbkdf2-sha256$600000$salt$hash] with
    salt and hash in hexadecimal, are read as well. *)

val needs_rehash : ?iterations:int -> string -> bool
(** [needs_rehash stored] is [true] if [stored] was written by Kirin before
    3.0, uses fewer iterations than [iterations] (default
    {!default_iterations}), or is a text that {!verify} answers with an
    error. *)

val pbkdf2 :
  password:string -> salt:string -> iterations:int -> dk_len:int -> string
(** PBKDF2 with HMAC-SHA256: a key of [dk_len] bytes.
    @raise Invalid_argument if [iterations] or [dk_len] is not positive, or if
    [dk_len] is above the limit of RFC 8018, (2{^32} - 1) * 32. *)

type strength = Weak | Fair | Good | Strong

val check_strength : string -> strength
val strength_to_string : strength -> string
