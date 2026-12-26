(** Messages of JSON-RPC 2.0 as MCP uses them: one at a time, with parameters by
    name, and with ids that are never null. *)

(** It goes back as it came, digit by digit. *)
type id = [ `Int of int | `Intlit of string | `String of string ]

(** Parameters that are not there are none. *)
type params = (string * Yojson.Safe.t) list

type message =
  | Request of { id : id; meth : string; params : params }
  | Notification of { meth : string; params : params }

(** What went wrong. The protocol has a number for each. *)
type code =
  | Parse_error  (** -32700 *)
  | Invalid_request  (** -32600 *)
  | Method_not_found  (** -32601 *)
  | Invalid_params  (** -32602 *)
  | Internal_error  (** -32603 *)
  | Resource_not_found  (** -32002, until 2025-11-25 *)
  | Header_mismatch  (** -32020, since 2026-07-28 *)
  | Unsupported_version  (** -32022, since 2026-07-28 *)

type error = { code : code; message : string; data : Yojson.Safe.t option }

val error : ?data:Yojson.Safe.t -> code -> string -> error

(** The members of a result, or an error. *)
type reply = ((string * Yojson.Safe.t) list, error) result

(** [read text] is the message in [text]. An error comes with the id of the
    request that it answers, if there is one. *)
val read : string -> (message, id option * error) result

(** [id_of json] is [None] for what cannot be an id. *)
val id_of : Yojson.Safe.t -> id option

(** {1 What a server sends} *)

val response : id -> reply -> Yojson.Safe.t

(** An error, also for a message whose id nobody knows. *)
val failure : id option -> error -> Yojson.Safe.t

val notification : string -> params -> Yojson.Safe.t
