(** A call that runs a function of the application, and the messages that the
    client gets about it. *)

type t

type message =
  | Progress of Yojson.Safe.t  (** A notification. More messages follow. *)
  | Last of Yojson.Safe.t  (** The response. *)
  | Cancelled  (** There is no response. *)

(** [start ~fork id params work] runs [work] in the fiber that [fork] starts.
    [work] is [None] when nobody wants its answer any more.

    There is progress when [params] have a token for it. Of all reports so far only
    the highest one is kept, so a client that is slow to take them does not hold up
    the work. *)
val start :
  fork:((unit -> Jsonrpc.reply option) -> Jsonrpc.reply option Eio.Promise.or_exn) ->
  Jsonrpc.id ->
  Jsonrpc.params ->
  (report:(Call.progress -> unit) -> Jsonrpc.reply option) ->
  t

(** Waits for the next message. *)
val next : t -> message

(** [pass_on t send message] sends [message] and all that follow. *)
val pass_on : t -> (Yojson.Safe.t -> unit) -> message -> unit
