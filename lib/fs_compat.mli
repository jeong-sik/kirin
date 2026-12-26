(** Files for code that runs in a server, before it, and in tests.

    In a server, reading and writing goes through Eio, so other requests go on in
    the meantime. {!set_fs} says so, and {!Kirin.start} calls it. Without it these
    functions use the blocking calls of the operating system.

    Both ways do the same. When the system refuses something, they raise
    [Sys_error] with the path and the reason, for example
    ["config.json: No such file or directory"]. *)

(** [set_fs fs] is for the rest of the program:
    {[
      Eio_main.run @@ fun env ->
      Fs_compat.set_fs (Eio.Stdenv.fs env)
    ]} *)
val set_fs : Eio.Fs.dir_ty Eio.Path.t -> unit

(** {1 Content}

    All of these raise [Sys_error]. *)

(** [load path] is the content of a file, byte by byte as it is there. *)
val load : string -> string

(** The same. *)
val load_binary : string -> string

(** [save path content] replaces the content of a file, or adds to its end with
    [~append:true]. It makes the file and the directories above it if they are not
    there. *)
val save : ?append:bool -> string -> string -> unit

(** {1 Directories} *)

(** [mkdir_p path] makes a directory and the ones above it, unless they are there.
    @raise Sys_error also when one of them is a file. *)
val mkdir_p : string -> unit

(** [readdir path] is the names of what a directory contains, sorted.
    @raise Sys_error *)
val readdir : string -> string list

(** [file_exists path] is [true] if there is anything at [path], also a directory.
    It is [false] if we may not look. *)
val file_exists : string -> bool

(** [is_directory path] is [false] if there is nothing. *)
val is_directory : string -> bool
