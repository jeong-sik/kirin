(* with type post = { revision : int } *)
(** The name of one version of a response (RFC 9110, 8.8.3).

    A client that keeps a response sends its tag back later, and gets a 304
    without a body when the tag is still the same: see {!Conditional}. *)

type t = private
  | Strong of string
      (** Two responses with this tag have the same bytes. (A page that
          {!Compress.middleware} compresses again can have others, see there.) *)
  | Weak of string
      (** Two responses with this tag say the same, but the bytes may differ. *)

(** {1 The tag of a page}

    A 304 says that what the client has is still right. So the tag has to change
    with {e everything} that the page is made of. What it does not name stays old
    for those who have the page: a reload does not help, because the browser asks
    with the same tag again.

    {!generate} takes the finished body, so nothing can be missing. To save the work
    of making the page as well, name its parts with {!weak}. *)

(** [generate content] is the strong tag of a response with this body: the
    beginning of its SHA-256. {!Conditional.middleware} uses it. *)
val generate : string -> t

(** [weak parts] is for a page that is made of [parts]:
    {[
      (* When the program starts. *)
      let release =
        Digest.to_hex (Digest.file Sys.executable_name) ^ Static.version assets

      Etag.weak [ string_of_int post.revision; release; user_name; language ]
    ]}

    - The revision of what the page shows, and for a list those of all its entries.
    - The release: the layout is in the program, and the names of the style sheets are
      in the page. {!Static.version} names the files. The hash of the program names
      the rest, and so does the commit that it was built from.
    - The user, when the page says who is logged in or shows what this user may do.
    - The language, also when it comes from the [Accept-Language] of the request.

    Each part can be any text. The tag has a hash of them, and [["ab"; "c"]] is not
    [["a"; "bc"]].

    It is weak because nobody has compared the bytes. So a download cannot go on
    where it stopped with it, and [If-Match] refuses it. *)
val weak : string list -> t

(** [strong text] is the tag ["text"], for something with a version of its own, such
    as a document that is changed with [If-Match]. It is a promise about every byte:
    when a new release writes the same document in another way, [text] has to change
    too.
    @raise Invalid_argument if [text] has a space, a quotation mark or a control
    character. *)
val strong : string -> t

(** [of_sha256 hash] is {!generate} for a body that was hashed already. *)
val of_sha256 : Digestif.SHA256.t -> t

(** [map f tag] is a tag of the same kind with [f text] in place of its text. This is
    how {!Compress} names the compressed form of a page.
    @raise Invalid_argument as {!strong} does. *)
val map : (string -> string) -> t -> t

(** [set tag response] is [response] with [tag] instead of the ETag that it had. *)
val set : t -> Response.t -> Response.t

(** The value of an ETag field: ["\"rev-7\""] or ["W/\"rev-7\""]. *)
val to_string : t -> string

(** [parse value] reads what {!to_string} writes. [None] for anything else, such
    as a tag without quotation marks. *)
val parse : string -> t option

(** [parse_list value] is every tag in the value of an [If-None-Match] or
    [If-Match] field. What is no tag is left out. *)
val parse_list : string -> t list

(** {1 Comparison} *)

(** [equal_strong a b] is [true] when both stand for the same bytes: they have
    the same text, and neither is weak. *)
val equal_strong : t -> t -> bool

(** [equal_weak a b] is [true] when both have the same text. *)
val equal_weak : t -> t -> bool
