(* with
   type user = { id : int }
   module My_logger : sig val write : 'a end *)
(** The log: what the application and Kirin tell the one who runs them.

    {[
      Kirin.Logger.info "Signed up" ~ctx:[ ("user", `Int user.id) ]
    ]}

    There is one log in a process. It works in every domain, before there is a server
    and after it, with an event loop and without one, but not in the handler of a signal.
    While {!Server.run} is at work, threads of the log write the lines, so that no request
    waits for whoever reads them. Otherwise, who says something also writes it, and waits for
    the reader, unless the program has called {!start}.

    @since 1.0.0
    @status stable *)

(** {1 Saying something} *)

(** Kirin itself uses them like this:
    - [Error]: something is broken, such as an exception that nobody has handled
    - [Warn]: it goes on, but somebody should have a look: a limit was reached, a
      handler took too long
    - [Info]: what happens, such as the start of the server
    - [Debug]: what helps to find a defect *)
type level = Debug | Info | Warn | Error

(** [info fmt] writes a message:
    {[ Kirin.Logger.info "Imported %d rows" (List.length rows) ]}

    [ctx] are values that belong to it. They keep their types in JSON, so whoever reads
    the log does not have to find them in the text. [backtrace] says where an exception
    has come from.

    A message is one line, whatever is in it: a new line becomes [\n], and what else
    gives orders to a terminal is escaped too. So nothing that a client sends can look
    like a line of its own. Of a text that is longer than 8 KiB, the beginning is kept.

    What is said while a request is served has its id, wherever that is: in a view, in the
    function of a stream, in {!Request.fork} and {!Request.background}. Only code in a thread
    of its own, or in another domain without {!Owner}, does not know it.

    When the level is not written, the message is not made. *)
val info :
  ?ctx:(string * Yojson.Safe.t) list ->
  ?backtrace:Printexc.raw_backtrace ->
  ('a, unit, string, unit) format4 ->
  'a

val debug :
  ?ctx:(string * Yojson.Safe.t) list ->
  ?backtrace:Printexc.raw_backtrace ->
  ('a, unit, string, unit) format4 ->
  'a

val warn :
  ?ctx:(string * Yojson.Safe.t) list ->
  ?backtrace:Printexc.raw_backtrace ->
  ('a, unit, string, unit) format4 ->
  'a

val error :
  ?ctx:(string * Yojson.Safe.t) list ->
  ?backtrace:Printexc.raw_backtrace ->
  ('a, unit, string, unit) format4 ->
  'a

(** {1 Where it goes} *)

(** [configure ()] changes what is given, for the whole process, and leaves the rest as
    it is:
    - [min_level] is the lowest level that is written, [Info] at first
    - [format] is text or JSON. As long as nobody says it, a terminal gets text and
      everything else gets JSON
    - [output] is where the lines go, [stderr] at first: stdout belongs to the program
    - [errors] is another place for warnings and errors. Without it they go to [output]
      as well

    The line from above, as text and as JSON:
    {v
2026-12-26T09:30:00.123Z INFO  Signed up user=42
{"timestamp":"2026-12-26T09:30:00.123Z","level":"INFO","message":"Signed up","context":{"user":42}}
    v}

    With another [output] or [errors], it returns when the lines before are written, so
    that their channel can be closed then. When nobody has read any of them for a second,
    it returns too. If their channel is closed then, what still waits is {!lost}. *)
val configure :
  ?min_level:level ->
  ?format:[ `Json | `Text ] ->
  ?output:out_channel ->
  ?errors:out_channel ->
  unit ->
  unit

(** How many lines this process has lost. While a server runs, nobody waits for the one who
    reads the log: when 8 MiB wait for them, the next lines are left out, and a line in their
    place says how many. The channel for [errors] has 8 MiB of its own, and does not wait for
    the other one. Lines that a channel refuses count too, on a full disk for example. *)
val lost : unit -> int

(** {1 A logger of your own} *)

type entry = {
  time : float;  (** Seconds since 1970. *)
  level : level;
  source : string option;
      (** The name of the source, for a message that a library has written with [Logs]. *)
  message : string;  (** As it was given: neither escaped nor cut. *)
  context : (string * Yojson.Safe.t) list;
  backtrace : string option;
  request_id : string option;
      (** The {!Request.id}, when this was said while a request was served. *)
  trace_id : string option;
  span_id : string option;
      (** Where in a {!Trace} it was said. None for a trace that is not kept. *)
}

(** [finished request] writes the line that a server has about a request: what was asked
    for, the status, how long it took, how many bytes went out, who asked, and what went
    wrong. The level is [Info].
    {v 2026-12-26T09:30:00.123Z INFO  GET /users/42 200 3.2ms 512B 127.0.0.1 request=b1946ac9 v}
    In JSON the parts are values too, see {!Finished.fields}. *)
val finished : Finished.t -> unit

(** [redirect fn] gives every entry from [min_level] on to [fn], and nothing is written
    here any more, until {!configure} gets an [output]:
    {[
      Kirin.Logger.redirect (fun { level; message; context; _ } ->
        My_logger.write (severity_of level) message context)
    ]}
    [fn] is called by whoever has something to say, in any domain, also outside of an
    event loop. It must not use this log itself. The caller does not hear of an exception
    of [fn]: the entry counts as {!lost}. Only a fiber that is cancelled itself, while [fn]
    waits, does not go on. *)
val redirect : (entry -> unit) -> unit

(** {1 Libraries}

    Many libraries write with [Logs]. When a server starts and nobody has set a reporter
    for them, their messages come out here as well, with the name of their source. How
    much they say is decided there, with [Logs.set_level], and not by [min_level]. *)

(** The reporter that the server sets. A program that has no server can do it too:
    [Logs.set_reporter (Kirin.Logger.reporter ())]. *)
val reporter : unit -> Logs.reporter

(** {1 Who writes the lines} *)

(** [start sw] sets the {!reporter}, and has threads write the lines until [sw] ends.
    The lines from before are written then, unless nobody has read any for a second.

    {!Server.run} does this for as long as it is at work. A program that serves in another
    way, or that only has a {!Schedule}, does it itself. With a {!Cluster} that is for the
    workers to do: the process that starts them should not have a second thread. *)
val start : Eio.Switch.t -> unit
