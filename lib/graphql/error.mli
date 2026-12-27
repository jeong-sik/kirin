(** The errors of an answer: what people read, and what programs look at. *)

type t = private {
  message : string;
  extensions : (string * Yojson.Safe.t) list;
}

(** [code] is the extension of this name, in place of one that is in [extensions]. *)
val make : ?code:string -> ?extensions:(string * Yojson.Safe.t) list -> string -> t

(** For what is the fault of the server. The log has the rest. *)
val internal : t

(** Where a value is in the answer, the innermost step first. *)
type path = step list

and step = Key of string | Index of int

val to_json : ?path:path -> t -> Yojson.Safe.t

(** An answer that has only this error, and no [data]. *)
val answer : ?path:path -> t -> Yojson.Safe.t
