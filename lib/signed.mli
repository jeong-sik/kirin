(** Texts that a client gets, and brings back unchanged: the token in a link that
    resets a password, or that ends a newsletter.

    {[
      let key = Kirin.Signed.key (Sys.getenv "SIGNING_KEY")
      let password_reset = Kirin.Signed.make ~key ~valid_for:3600 "password reset"

      let link user_id =
        "https://example.com/reset?token=" ^ Kirin.Signed.sign password_reset user_id

      let reset token =
        match Kirin.Signed.verify password_reset token with
        | Ok user_id -> ask_for_a_new_password user_id
        | Error `Expired -> Kirin.html "This link is too old."
        | Error `Invalid -> Kirin.not_found ()
    ]}

    The server stores nothing. The text has a signature (HMAC-SHA256), and it is
    accepted only by the declaration that signed it, and only for so long.

    {b It is not encrypted}: whoever has the text can read the value in it.

    {b It works as often as it is used.} For something that may happen only once,
    sign a value that changes when it happens. A password reset, for example,
    signs the user together with the time of the last change of the password, and
    compares that time when the link is opened.

    A signed cookie is {!Cookie.Signed}.

    @since 3.0.0
    @status stable *)

(** The key that signs, and others that are accepted as well. *)
type key = Signed_text.key

(** [key secret] signs with [secret], which is random and at least 32 bytes long;
    [openssl rand -hex 32] prints one. Whoever knows it can sign any value, so it
    stays out of the source code. One key is enough for all cookies and links of
    an application.

    [previous] holds keys that are accepted but do not sign. Replacing a key takes
    three releases. Then every value stays valid for its time, also while servers
    of two releases run side by side:
    + Add the new key to [previous].
    + Sign with the new key, and put the old one into [previous].
    + Drop the old key, once the values that it signed are no longer valid.

    @raise Invalid_argument if a key is shorter than 32 bytes. *)
val key : ?previous:string list -> string -> key

(** What a value is signed for. It is immutable, and any domain may use it. *)
type t

(** [make ~key ~valid_for purpose] signs values that are accepted for [valid_for]
    seconds. [purpose] is a text of your choice that no other declaration with
    this key has: a value that was signed for one purpose is [`Invalid] for every
    other one.

    When a release changes [valid_for], the shorter time counts for the values
    that are out already.

    @raise Invalid_argument if [valid_for] is not positive. *)
val make : key:key -> valid_for:int -> string -> t

(** [sign t value] is a text of letters, digits, [-], [_] and [.]. It can stand in
    a URL as it is. [clock] tells the time. The default is {!Time_compat}, which
    the server sets. *)
val sign : ?clock:_ Eio.Time.clock -> t -> string -> string

(** [verify t text] is the value that {!sign} was given.
    - [`Expired]: the signature is right, but the time is over. This is also the
      answer when the clock of the server that signed was more than five minutes
      ahead.
    - [`Invalid]: the text was changed, was signed for another purpose, or with a
      key that [t] does not have. *)
val verify :
  ?clock:_ Eio.Time.clock -> t -> string -> (string, [ `Invalid | `Expired ]) result
