(** The files of a directory that may be shown. Internal to the library.

    A file has the name that leads to it from the directory, such as
    ["css/app.css"]. A name with a part that starts with a dot is hidden, unless
    that part is in [hidden]. So is one that is not UTF-8, because no URL can name
    it. A link counts as what it leads to, as long as that is in the directory
    too. *)

(** [find ~hidden dir name] looks for one regular file now. [None] when there is
    none, or none that may be shown.
    @raise Disk.Unreadable *)
val find : hidden:string list -> string -> string -> Disk.file option

(** [list ~hidden dir] is every regular file, sorted by name in each directory. A
    link back to a directory above it is not followed.
    @raise Disk.Unreadable also when [dir] is not there. *)
val list : hidden:string list -> string -> (string * Disk.file) list
