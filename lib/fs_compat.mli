(** Files for code that runs in a server, before it, and in tests.

    In an event loop, each of these functions works in a thread, so other requests go on
    while the disk is busy. Where none runs, such as before the server starts, it just does
    its work. Both ways do the same.

    What has begun goes on to its end, also when the request is cancelled or has no time
    left, and the request waits for that. With a disk that does not answer, such as one in
    the network, this can take long. At most 64 calls are at work at the same time, in all
    domains together and with the files that {!Static} reads, because the system does not
    give endless threads. The next ones wait in line.

    In a request that is cancelled before its call begins, also in line, nothing begins any
    more: as all of Eio, these functions raise [Eio.Cancel.Cancelled] there. What has to be
    written even so, such as in [Fun.protect ~finally], needs [Eio.Cancel.protect].

    When the system refuses something, these functions raise [Sys_error] with the path
    and the reason, for example ["config.json: No such file or directory"]. *)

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
    never a part. When something fails, for example because the disk is full, the old text
    is still there. From this follows:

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
