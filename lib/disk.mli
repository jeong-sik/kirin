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

(** [content ~may_grow file] opens [file] when it is sent, and reads 64 KiB at a
    time. The file has to be the one that was found. With [may_grow] it may be
    longer by now, like a log that somebody writes to, and what was there before
    is sent. Without it the file has to have the same size and time as before.
    Otherwise the body raises {!Unreadable}. *)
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
