(* with module Client = Kirin_client *)
(** Events from a server ([text/event-stream]), as they come: the other end of
    [Kirin.Sse], and the way in which the APIs of language models answer.

    {[
      Client.with_response client `POST url ~headers ~body (fun response ->
        match response.status with
        | `OK -> Events.iter (fun event -> print_string event.data) (Events.of_body response.body)
        | status -> prerr_endline (Http.Status.to_string status))
    ]}

    The rules for lines and fields are those of the HTML standard (§9.2.6). *)

type event = {
  event : string;  (** Its name: ["message"] when the server does not say another. *)
  data : string;  (** The lines of the data with ["\n"] in between. *)
  id : string option;
      (** What the server has sent as an id, with this event or with one before it. *)
}

type t

(** [of_body body] reads [body] from its start. Nothing else may read it. *)
val of_body : Body.t -> t

(** [next t] waits for an event. It is [None] at the end of the body; an event that the
    server had not finished then is dropped.

    @raise Error.Failed when the body does not arrive, when nothing comes for
    {!Limits.t.silence} seconds, not even a comment, and when the data of an event or one
    of its lines is longer than {!Limits.t.body_size}. {!Kirin_client.with_response}
    returns this as an [Error]. *)
val next : t -> event option

(** [iter fn t] calls [fn] with each event until the body ends. *)
val iter : (event -> unit) -> t -> unit

(** {1 To ask again}

    The client does not ask again by itself when a stream ends: a language model would
    begin its answer anew. For a server that goes on where it was, these two say what
    to do. *)

(** The last id, for the header field [Last-Event-ID] of the next request. *)
val last_id : t -> string option

(** The seconds to wait before the next request, if the server has said so. *)
val pause : t -> float option
