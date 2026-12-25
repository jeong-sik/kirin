(** Forms that can have files: the body of a request whose Content-Type is
    [multipart/form-data].

    {!read} keeps a form in memory:

    {[
      let upload req =
        match Multipart.read req with
        | Error error -> Response.text ~status:(Multipart.status error) (Multipart.error_message error)
        | Ok { fields; files } ->
          let title = List.assoc_opt "title" fields in
          let document = List.assoc_opt "document" files in
          ...
    ]}

    {!iter} hands over each part while it arrives, so that a file need not fit
    into memory:

    {[
      let upload dir req =
        let save (part : Multipart.part) =
          match part.filename with
          | None -> ()
          | Some _ ->
            Eio.Path.with_open_out ~create:(`Exclusive 0o600)
              Eio.Path.(dir / Secure_random.random_hex 16)
              (Eio.Flow.copy part.body)
        in
        match Multipart.iter req save with
        | Ok () -> Response.empty `No_content
        | Error error -> Response.text ~status:(Multipart.status error) (Multipart.error_message error)
    ]}

    Names, file names and content types are what the client says about itself.
    They have no control characters, and bytes that are not UTF-8 are U+FFFD. A
    file name is never a path: what stands before its last [/] or [\] is taken
    off, and [.] and [..] become the empty text. Still store a file under a name
    of your own, because two clients can send the same one. Browsers write a
    quotation mark in a name as [%22]; it stays that way, since the same three
    characters can be in the name itself.

    @since 1.0.0
    @status stable *)

(** {1 Limits} *)

type limits = {
  max_parts : int;
  max_header_bytes : int;  (** The header lines of one part. *)
  max_field_bytes : int;  (** The content of one part that is not a file. *)
  max_bytes : int;  (** The whole body. What follows the closing delimiter is not read. *)
}

(** 1000 parts, 16 KiB for a header, 1 MiB for a field, 10 MiB for all. The
    [max_body_size] of the server is a limit of its own, which {!read} keeps to
    as well: for larger forms raise both. *)
val default_limits : limits

(** {1 Errors} *)

type error =
  | Not_multipart  (** The Content-Type is not [multipart/form-data]. *)
  | Bad_boundary  (** The Content-Type has no boundary, or not one of 1 to 70 allowed characters. *)
  | Too_many_parts of { max_parts : int }
  | Header_too_large of { max_header_bytes : int }
  | Field_too_large of { name : string; max_field_bytes : int }
  | Too_large of { max_bytes : int }
  | Cut_off  (** The body ends before its closing delimiter. *)
  | Malformed_part
      (** The header of a part is not a [Content-Disposition: form-data] with
          one [name], or not a header at all. *)

(** One line for people. It contains nothing that the client sent. *)
val error_message : error -> string

(** 415 for {!Not_multipart}, 413 for what goes over a limit, 400 for the rest. *)
val status : error -> Http.Status.t

(** {1 Part by part} *)

type part = {
  name : string;  (** The field of the form. Several files of one field come as several parts. *)
  filename : string option;
      (** [None] for a field that is not a file. The empty text when the client
          did not name the file. *)
  content_type : string option;  (** As the client wrote it. *)
  body : Eio.Flow.source_ty Eio.Resource.t;
      (** The content. It can be read while the function that got the part
          runs; afterwards reading raises [Invalid_argument]. *)
}

(** Reading a {!part.body} raises this when the upload breaks off or goes over a
    limit. {!iter} returns it as an [Error]: the function that got the part can
    clean up and let it pass. When the function catches it and returns, [iter]
    returns the [Error] all the same. A function that raises it refuses the form. *)
exception Failed of error

(** [iter req f] calls [f] with each part in the order of the form. What [f]
    does not read of a part is skipped. A file input that the user left empty
    is not a part.

    An error can come after [f] has had some of the parts, and after it has read
    a piece of the last one: undo there what [f] did. Exceptions of [f], and of
    the connection, pass through.

    The parts are not kept: {!Request.body} does not have them afterwards, and
    a second [iter] finds nothing. When the body was read before, with {!read}
    or {!Request.body}, the parts come from what was kept. *)
val iter : ?limits:limits -> Request.t -> (part -> unit) -> (unit, error) result

(** {1 In memory} *)

type file = {
  filename : string;  (** The empty text when the client did not name the file. *)
  content_type : string option;  (** As the client wrote it. *)
  content : string;
}

(** Both in the order of the form, with the name of the field first. A name
    that the form repeats is there once for each. *)
type t = { fields : (string * string) list; files : (string * file) list }

(** [read req] is the whole form. The fields are text: bytes that are not UTF-8
    become U+FFFD. {!Schema.decode_pairs} makes typed values of them, and of the
    files.

    The body is kept with {!Request.body}, so a middleware and the handler can
    both read the form. *)
val read : ?limits:limits -> Request.t -> (t, error) result
