(** Writes the lines of the log.

    Who has a line must not wait for the one who reads the log: a pipe whose reader is
    busy, a terminal that was stopped, a slow disk. So a line goes into a queue, and
    while a server runs a thread writes what is in there.

    It is a thread and no domain, because a program that has had a second domain cannot
    fork any more, and because every domain takes part in each minor collection.

    There is one queue in a process. One that was forked begins with an empty one. *)

(** [write channel line ~missing] writes [line], which ends with a newline. Without a
    thread it is the caller who writes, and waits.

    When too much is waiting, [line] is lost. Where [n] lines are missing, [missing n]
    is written, which is a line too. *)
val write : out_channel -> string -> missing:(int -> string) -> unit

(** How many lines of this process are lost: there was no room for them, or the channel
    has refused them. *)
val lost : unit -> int

(** [lose_one ()] counts one more. *)
val lose_one : unit -> unit

(** [start ()] makes a thread that writes from now on, and is the function that ends
    it. Several can be there at the same time: they take turns. *)
val start : unit -> unit -> unit

(** [flush ()] returns when nothing is waiting any more, or when nobody has read
    anything for a second. *)
val flush : unit -> unit
