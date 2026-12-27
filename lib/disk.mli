(** Files that are read while they are sent. What may wait for the disk runs in a
    thread, see {!With_or_without_eio.in_thread}. Internal to the library. *)

type file = { path : string; stats : Unix.stats  (** when it was found *) }

(** The system does not let us read [path], or it is another file by now. *)
exception Unreadable of { path : string; reason : string }

(** [find path] is the regular file at [path], after following links. [None] when
    there is none, also because [path] goes through something that is no
    directory, or has a name that no file can have.
    @raise Unreadable for example when a directory may not be searched. *)
val find : string -> file option

type now =
  | Whole of string  (** All of the file, when that is not more than 64 KiB. *)
  | Larger of file  (** Nothing was read. *)
  | Gone  (** [look] has found none. *)

(** [now look] is the file that [look ()] finds. A small one is read at once. If
    somebody puts another file in its place between the two, this looks again, but only
    once.
    @raise Unreadable *)
val now : (unit -> file option) -> now

(** [content ~may_grow file] opens [file] when it is sent, and reads 64 KiB at a
    time, each when the connection can use them (see {!Response.streamed}). The file has
    to be the one that was found, and nothing of a block is sent when it is another one after
    reading it. With [may_grow] it may be longer by now, like a log that somebody writes to,
    and what was there before is sent. Without it the file has to have the same size and time
    as before. Otherwise the body raises {!Unreadable}.

    The time is the one that programs can set (mtime). So another content with the same
    size and time, written into the old file, goes out as if it was the old one. The
    system also has a time that nobody can set (ctime). But a [chmod] or a new hard
    link changes that one too, and then every request for the file would fail until the
    program starts again.

    The client has got nothing before the first block is there, except for the head when a
    response of HTTP/2 has to wait for its turn. Until something has left, the time of the
    handler goes on, and when it is over, the body raises
    {!Kirin_http.Application.Too_slow}: the client gets a 504. *)
val content : may_grow:bool -> file -> Representation.content

(** [read file take] gives the whole content of [file] to [take], block by block.
    @raise Unreadable as the body of {!content} without [may_grow]. *)
val read : file -> (string -> unit) -> unit

(** {1 For {!Directory}} *)

(** [reading path f] is [f ()] in a thread. An error of the system becomes
    {!Unreadable}, for [path] unless it names another one. *)
val reading : string -> (unit -> 'a) -> 'a

(** [if_there f] is [f ()], or [None] when it fails because nothing is there. *)
val if_there : (unit -> 'a option) -> 'a option
