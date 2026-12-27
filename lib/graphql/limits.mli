(** What a client may ask for in one request, see {!Kirin_graphql.limits}. *)

type t = {
  bytes : int;
  fields : int;
  nesting : int;
  batch : int;
}

val default : t
