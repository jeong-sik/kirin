type config = {
  prefix : string;
  enable_batching : bool;
  max_batch_size : int;
}
val default_config : config
val parse_path : prefix:string -> string -> string option

(** The parameter [input] of the query string as JSON, [`Null] without it. *)
val parse_query_input : Kirin.Request.t -> (Yojson.Safe.t, string) result

(** A body as JSON, [`Null] for an empty one. *)
val parse_body_input : string -> (Yojson.Safe.t, string) result
val success_response : Yojson.Safe.t -> Kirin.Response.t
val error_response : ?code:int -> string -> Kirin.Response.t
val not_found_response : string -> Kirin.Response.t

(** Answers a GET. A mutation is not run: the answer is 405, with POST as the method to
    use. *)
val handle_query :
  'a Trpc_router.t ->
  (Kirin.Request.t -> 'a) -> string -> Kirin.Request.t -> Kirin.Response.t
val handle_mutation :
  'a Trpc_router.t ->
  ('b -> 'a) -> string -> Yojson.Safe.t -> 'b -> Kirin.Response.t
val handle_batch :
  config:config ->
  'a Trpc_router.t ->
  ('b -> 'a) -> Yojson.Safe.t -> 'b -> Kirin.Response.t

(** Answers a GET with the result of a query, and a POST with that of a query, a mutation or a
    batch. The Content-Type of a POST has to be [application/json], everything else gets
    415, also a POST without a body: other sites can send that with the cookies of a user. *)
val create_handler :
  ?config:config ->
  ctx_factory:(Kirin.Request.t -> 'a) ->
  'a Trpc_router.t -> Kirin.Request.t -> Kirin.Response.t

(** {!create_handler} for both methods of all paths below the prefix. *)
val routes :
  ?config:config ->
  ctx_factory:(Kirin.Request.t -> 'a) ->
  'a Trpc_router.t -> Kirin.Router.route list
