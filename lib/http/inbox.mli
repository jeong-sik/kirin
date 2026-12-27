(** The body of a request as it arrives on a stream of HTTP/2.

    Its frames arrive whether somebody reads them or not. How many bytes may wait here is
    what the window of the stream says (RFC 9113 §5.2): {!Frame.default_window} as long
    as nobody reads, and more for a body that is being read. *)

type t

(** [create ~length ~window ~give] is for a request that has announced [length] bytes.
    When somebody begins to read, the window grows to [window] bytes. [give n] has to tell
    the client that it may send [n] more. *)
val create : length:int option -> window:int -> give:(int -> unit) -> t

(** [add t ~size data] takes what a DATA frame brings. [size] is the length of its
    payload: the padding uses the window too. *)
val add : t -> size:int -> Cstruct.t -> (unit, Frame.error) result

(** [finish t] is for the end of the request. *)
val finish : t -> (unit, Frame.error) result

(** [cut t] is for a stream that ends before the request does. Whoever reads gets
    [Body.Failed Cut_short]. *)
val cut : t -> unit

(** [is_finished t] is [true] after {!finish}. *)
val is_finished : t -> bool

(** The number of bytes of the body that have arrived. *)
val received : t -> int

(** [await t] waits until there is something to read, or nothing more has to come. *)
val await : t -> unit

(** [body t ~ensure ~limit] is the body. It calls [ensure ()] where it needs {!await}[ t],
    so that the connection can add a time limit to the wait. *)
val body : t -> ensure:(unit -> unit) -> limit:int -> Body.t
