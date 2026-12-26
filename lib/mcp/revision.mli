(** The revisions of the protocol, and how a request says which one it follows. *)

type era =
  | Modern  (** 2026-07-28: every request says in its [_meta] all there is to know. *)
  | Legacy  (** 2025-11-25 and 2025-06-18: a handshake comes first. *)

val modern : string

(** The revisions of {!Legacy}, the newest one first. *)
val legacy : string list

(** The revisions that a request can name which stands for itself, as clients get to
    know them.

    Those of {!Legacy} are not in here, although the server speaks them. A client
    could take one from this list and send it without a handshake, and would get the
    same error again. The price: a client that knows them and something after
    {!modern}, but not {!modern}, gives up here, and a handshake would have worked. *)
val supported : Yojson.Safe.t

(** What the server answers to a client that would like [requested]: the same, or
    the newest one that it has, and then the client decides whether to go on. *)
val agree_on : requested:string -> string

(** {1 [_meta]} *)

(** Whether the parameters name a revision. Requests of {!Legacy} do not. *)
val is_named : Jsonrpc.params -> bool

(** The name of the revision. *)
val named : Jsonrpc.params -> (string, Jsonrpc.error) result

(** [check name params] is an error when [name] is not {!modern}, or when
    something else is missing that it wants in [_meta]. *)
val check : string -> Jsonrpc.params -> (unit, Jsonrpc.error) result

(** With this the client wants to know how far the work is. *)
val progress_token : Jsonrpc.params -> Jsonrpc.id option
