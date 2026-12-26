(** Cryptographically secure random values.

    Bytes come from [/dev/urandom], the operating system CSPRNG. Use this
    module for values an attacker must not predict: session ids, CSRF and
    OAuth2 state, CSP nonces, signaling peer ids. [Stdlib.Random] is a
    seedable PRNG whose output can be reproduced, so it is not suitable for
    these values.

    Every function raises [Unix.Unix_error] if [/dev/urandom] cannot be opened
    or read, and [Failure] if the read ends early. *)

(** [random_bytes n] returns [n] random bytes.
    @raise Invalid_argument if [n < 0]. *)
val random_bytes : int -> bytes

(** [random_string n] returns [n] random bytes as a string.
    @raise Invalid_argument if [n < 0]. *)
val random_string : int -> string

(** [random_base64url n] encodes [n] random bytes as unpadded base64url
    ([A-Z a-z 0-9 - _]).
    @raise Invalid_argument if [n < 0]. *)
val random_base64url : int -> string

(** [random_hex n] encodes [n] random bytes as [2 * n] lowercase hex
    characters.
    @raise Invalid_argument if [n < 0]. *)
val random_hex : int -> string
