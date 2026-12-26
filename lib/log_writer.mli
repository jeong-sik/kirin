(** Writes the lines of the log.

    Who has a line must not wait for the one who reads the log: a pipe whose reader is
    busy, a terminal that was stopped, a slow disk. So a line goes into a queue, and
    while a server runs, threads write what is in there. Each channel has a queue of its
    own, and one that nobody reads does not hold up the other.

    They are threads and no domains, because a program that has had a second domain cannot
    fork any more, and because every domain takes part in each minor collection.

    A process that was forked begins without any lines and without a thread. *)

(** [write channel line ~missing] writes [line], which ends with a newline. When there is
    nobody to write it, see {!start} and {!in_steps}, the caller does that, and waits.

    When too much is waiting for the channel, [line] is lost. Where [n] lines are missing,
    [missing n] is written, which is a line too. When a line was written in part, because
    a disk was full, the next one still begins at the beginning of a line. *)
val write : out_channel -> string -> missing:(int -> string) -> unit

(** How many lines of this process are lost: there was no room for them, or the channel
    has refused them. *)
val lost : unit -> int

(** [lose_one ()] counts one more. *)
val lose_one : unit -> unit

(** [flush ()] returns when nothing is waiting any more, or when nobody has read
    anything for a second. *)
val flush : unit -> unit

(** {1 Who writes} *)

(** [start ()] makes threads that write from now on, and is the function that ends them.
    They still write what is there then. Several can be started at the same time: they
    take turns. *)
val start : unit -> unit -> unit

(** [in_steps fn] is [fn step]. Meanwhile [step ()] writes as much as the channels take
    at once, and nobody else writes or waits.

    This is for a process that forks, which should not have a thread. OCaml makes one more
    for the first one, by which the others take turns, and up to 5.6 it does not notice that
    this one is missing in the child
    ({{:https://github.com/ocaml/ocaml/issues/15255}ocaml#15255}). There, a thread that
    computes would hold up everything else. *)
val in_steps : ((unit -> unit) -> 'a) -> 'a
