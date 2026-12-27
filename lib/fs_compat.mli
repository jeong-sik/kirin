(** Files for code that runs in a server, before it, and in tests.

    In a server, {!load} and the functions for directories go through Eio. {!set_fs}
    says so, and {!Kirin.start} and {!Kirin.run} call it. Without it, and where no event
    loop runs, such as in a function for [Eio_unix.run_in_systhread], they use the
    blocking calls of the operating system. Both ways do the same.

    With Eio other requests go on between two steps, for example between two parts of a
    file that is read. With io_uring they also do while the disk works. Without it, on
    macOS and where a container does not allow it, a step holds up all requests of this
    domain until the disk is ready. {!save} waits in a thread of its own.

    When the system refuses something, these functions raise [Sys_error] with the path
    and the reason, for example ["config.json: No such file or directory"]. *)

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

(** [save path content] makes [content] the content of the file [path]. It also makes
    the file and the directories above it if they are not there.

    The content goes into a new file in the same directory, which then takes the place
    of the old one. So whoever reads at the same time gets the old text or the new one,
    never a part. When something fails, the old text is still there. When the request
    ends in the middle, it is one of the two. From this follows:

    - The program has to be allowed to make files in the directory. A file that is
      mounted into a container by itself cannot be saved.
    - The new file has the permissions of the old one. It also has its group if this
      program may use that, and its user if root runs the program. Hard links keep the
      old text. A symbolic link stays, and the file that it leads to is replaced.
    - A program that is killed at this moment leaves the new file behind. It has a name
      like [.kirin-412-7].
    - It does not wait until the disk has everything. A power failure can cost both.

    Everybody on this machine may read a new file (0o644) and a new directory (0o755),
    unless the umask says something else. For a secret, make the file with other
    permissions first.

    Devices and pipes get the content directly.

    With [~append:true] the content goes directly to the end of the file, for example
    of a log. Two texts that are added at the same time can mix, a reader can see a part
    of one, and a part can stay when something fails. *)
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
