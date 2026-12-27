(** What Eio does for the fibers of a server, in code that also has to work where
    no Eio loop runs: before the server starts, and in a test of one function.
    Internal to the library. *)

(** [yield ()] lets other fibers run. Without Eio there are none. *)
val yield : unit -> unit

(** [is_cancelled ()] is [true] when somebody has cancelled this fiber. An exception does
    not tell: [Cancelled] also comes out of other work that a fiber waits for. *)
val is_cancelled : unit -> bool

(** [in_thread f] is [f ()], in a thread of the operating system, so that other
    fibers go on while [f] waits, for a disk for example, or computes in a C
    library. Without Eio [f] just runs. [f] must not use Eio itself.

    It ends when [f] has ended, also when the fiber is cancelled in the meantime:
    what [f] opened is never lost.

    At most 64 of these calls are at work at the same time, in all domains together. The next
    one waits in line until one of them has ended. When its fiber is cancelled there, [f]
    never runs. *)
val in_thread : (unit -> 'a) -> 'a

(** [in_extra_thread f] is the same without the line. It is for something that has to get done
    while everything else hangs, and that a program does once, not for each request. *)
val in_extra_thread : (unit -> 'a) -> 'a
