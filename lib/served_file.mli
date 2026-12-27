(** A file with everything that a response says about it. Internal to the library. *)

type t

(** [with_cache policy file] also has this Cache-Control. *)
val with_cache : Cache_control.t -> t -> t

(** [answer req file] is the response, see {!Representation.answer}. A client that takes
    gzip gets that form, if [file] has one. *)
val answer : Request.t -> t -> Response.t

(** [now ~content_type look] is the file that [look ()] finds at this moment, without a
    gzip form. The version of a file up to 64 KiB is its content. A larger one is read
    while it is sent, and its version is its size and its times on this machine.
    @raise Disk.Unreadable *)
val now : content_type:string -> (unit -> Disk.file option) -> t option

type loaded = { name : string; hash : Digestif.SHA256.t; file : t }

(** [load ~types ~memory dir files] reads the [files] of [dir]. It keeps at most [memory]
    bytes, and says in the log when that is not enough for all of them.
    @raise Disk.Unreadable *)
val load :
  types:Media_type.table -> memory:int -> string -> (string * Disk.file) list -> loaded list
