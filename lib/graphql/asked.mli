(** What a request asks for: the parameters [query], [operationName] and [variables] of
    {{:https://http-spec.graphql.org/}GraphQL over HTTP}. *)

type t = {
  document : string;  (** The parameter [query], which has one or more operations. *)
  operation_name : string option;
  variables : (string * Yojson.Safe.t) list;
}

(** With a text for the client. *)
type problem =
  | Not_json of string
  | Not_a_request of string  (** A parameter is missing, there twice, or no text or object. *)

(** For the body of a POST. *)
val of_json : Yojson.Safe.t -> (t, problem) result

(** For the query string of a GET. *)
val of_query : Kirin.Request.t -> (t, problem) result
