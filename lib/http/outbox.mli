(** What an HTTP/2 connection sends: the frames of many streams on one socket.

    One fiber writes. Whoever has something to send gives it to that fiber and waits
    until the operating system has taken it, as with {!Output}: there is no queue for a
    client that reads slowly. The streams take turns, with one frame each.

    What needs no window goes first: the heads of responses, and the answers to frames of
    the client. *)

type t

(** [create ~sw ~timers ~limit output] writes to [output] from a fiber of [sw].

    The client opens a window for what it wants to get, one for the connection and one
    for each stream (RFC 9113 §5.2). It has [limit] seconds for every
    {!Output.slice_size} bytes. The time runs only while something waits for the window,
    and does not begin again when that opens by a few bytes. *)
val create : sw:Eio.Switch.t -> timers:Timers.t -> limit:float -> Output.t -> t

(** Resolved when nothing can be sent any more: the client did not take what was
    written, or did not open the window of the connection, or the connection is lost. *)
val failed : t -> Output.failure Eio.Promise.t

(** [add t write] sends the frames that [write] adds to the buffer. They need no window,
    and leave in the order in which they were added. This does not wait. *)
val add : t -> (Buffer.t -> unit) -> unit

(** [flush t] waits until the operating system has taken everything from {!add} and
    {!head}.
    @raise Output.Failed when that is not going to happen. *)
val flush : t -> unit

(** The number of bytes for which {!flush} would wait. *)
val waiting : t -> int

(** {1 Streams} *)

(** The side of a stream on which the response goes. *)
type stream

(** [open_stream t id] stays until {!forget}. *)
val open_stream : t -> int -> stream

(** [head stream ~ends fields] sends the head of a response. With [ends] nothing follows
    it. This does not wait: call {!flush} or {!send} for that.
    @raise Output.Failed after {!close}.
    @raise Invalid_argument in another domain than that of the connection. *)
val head : stream -> ends:bool -> Hpack.field list -> unit

(** [send stream ~ends data] sends the next bytes of the body, and returns when the
    operating system has taken them, together with the head. With [ends] they are the last
    ones. Several fibers may send, one after another.
    @raise Output.Failed with [Stalled] when the client did not open the window of the
    stream, with [Interrupted] after a [send] that was cancelled when a part of its bytes
    had left. The first failure is final.
    @raise Invalid_argument in another domain than that of the connection. *)
val send : stream -> ends:bool -> string -> unit

(** [await_turn stream] is for whoever has the next data of the body somewhere else. It
    returns when the connection can use them. Then they should be there soon: only
    {!most_turns} streams of a connection can have their turn at the same time. It is over
    when {!send} has passed on all that it got, or has to wait for the window of the stream.
    So the data of a stream that the client has stopped keep nobody waiting, and a stream
    whose window is closed gets no turn.
    @raise Output.Failed as {!send} does. The time of the window counts here too.
    @raise Invalid_argument in another domain than that of the connection. *)
val await_turn : stream -> unit

(** Whether {!await_turn} would return at once. *)
val is_its_turn : stream -> bool

(** 4. While the last bytes of the one are written, the next one gets its data. *)
val most_turns : int

(** [has_ended stream] is [true] when a whole response was sent. *)
val has_ended : stream -> bool

(** Why {!send} fails, if it does. *)
val failure : stream -> Output.failure option

(** The number of bytes that were sent for [stream], with the headers of its frames. When the
    connection has failed, the operating system may not have taken the last ones. *)
val sent : stream -> int

(** [close stream failure] lets every [send] fail, also one that waits now. *)
val close : stream -> Output.failure -> unit

val forget : stream -> unit

(** {1 What the client allows} *)

(** [apply t settings] does what the client asks for. *)
val apply : t -> Frame.setting list -> (unit, Frame.error) result

(** [allow t n] opens the window of the connection by [n] bytes. *)
val allow : t -> int -> (unit, Frame.error) result

(** [allow_stream stream n] opens the window of the stream. *)
val allow_stream : stream -> int -> (unit, Frame.error) result
