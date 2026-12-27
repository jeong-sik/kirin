(** What files and responses hold, such as [text/css].

    A table knows the media type of a file from the ending of its name, and which
    types are worth compressing. {!Static} and {!Compress} use {!default}, unless
    they get another table:
    {[
      let types =
        Media_type.(
          default
          |> add ~ext:".gpx" "application/gpx+xml"
          |> add ~ext:".glb" "model/gltf-binary")
    ]} *)

(** Whether a text is a media type, with parameters or without, such as
    ["text/css; charset=utf-8"]. *)
val is_valid : string -> bool

type table

(** Pages, scripts, data, images, fonts, sound, video, documents and archives.
    Text files count as UTF-8. *)
val default : table

(** [add ~ext content_type table] gives files whose name ends in [ext] this type,
    also when [table] has another one for them. Upper and lower case are the
    same. A type that starts with [text/] or ends in [+json] or [+xml] is text,
    and gets smaller. Say it with [~compresses:true] for others.
    @raise Invalid_argument if [ext] is not a dot and what follows the last dot
    of a name, or if [content_type] is not a media type. *)
val add : ext:string -> ?compresses:bool -> string -> table -> table

(** [find table name] is the Content-Type for a file with this name, or [None] when its
    ending is not in the table. *)
val find : table -> string -> string option

(** [of_name table name] is the same, with [application/octet-stream] for the others.
    Browsers save such a file instead of showing it. *)
val of_name : table -> string -> string

(** [compresses table content_type] is [true] when gzip and its like make this type
    smaller. Parameters such as [charset] do not matter. Images, sound, video and archives
    are compressed already. *)
val compresses : table -> string -> bool
