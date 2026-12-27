(** What Eio does for the fibers of a server, in code that also has to work where
    no Eio loop runs: before the server starts, and in a test of one function.
    Internal to the library. *)

(** [yield ()] lets other fibers run. Without Eio there are none. *)
val yield : unit -> unit

(** [is_cancelled ()] is [true] when somebody has cancelled this fiber. An exception does
    not tell: [Cancelled] also comes out of other work that a fiber waits for. *)
val is_cancelled : unit -> bool

(** {1 Threads}

    These functions work in a thread of the operating system, so other fibers go on
    meanwhile. Without Eio they just do their work. The system does not give endless
    threads, so there is a number of them for each kind of work, in all domains together. *)

(** [in_thread f] is [f ()], for an [f] that may wait for a disk. [f] must not use Eio
    itself.

    It ends when [f] has ended, also when the fiber is cancelled in the meantime:
    what [f] opened is never lost.

    At most 64 of these calls are at work at the same time. The next one waits in line
    until one of them has ended. When its fiber is cancelled there, [f] never runs. *)
val in_thread : (unit -> 'a) -> 'a

(** [compute f] is the same for an [f] that computes, for example in a C library that lets
    go of the lock of OCaml. As many of these calls are at work at the same time as the
    machine has cores. They have a line of their own, so nobody waits for a computation who
    wants something from the disk, and the other way round. *)
val compute : (unit -> 'a) -> 'a

(** [close fd] closes a file that was only read. A disk that does not answer lets this wait
    too. It does its work also when the fiber is cancelled, and does not raise.

    Nobody waits in line for this. It has 64 threads of its own. While all of them hang it
    returns at once, and the first one that is done closes [fd] too. *)
val close : Unix.file_descr -> unit

(** [in_extra_thread f] is {!in_thread} without the line. It is for something that has to
    get done while everything else hangs, and that a program does once, not for each
    request. *)
val in_extra_thread : (unit -> 'a) -> 'a
