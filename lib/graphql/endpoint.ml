module Request = Kirin.Request
module Response = Kirin.Response
module Sse = Kirin.Sse

type 'ctx t = {
  schema : 'ctx Schema.t;
  limits : Limits.t;
  introspection : bool;
  context : Request.t -> 'ctx;
}

(* -- What the client can use --------------------------------------------------------------- *)

type format =
  | Json
  | Graphql_json
  | Events

let media_type = function
  | Json -> "application/json"
  | Graphql_json -> "application/graphql-response+json"
  | Events -> "text/event-stream"

(* A client that names none of them, such as a browser or curl, gets the first one. *)
let formats = [ Json; Graphql_json; Events ]

let wanted req =
  Option.bind
    (Request.preferred (List.map media_type formats) req)
    (fun name -> List.find_opt (fun format -> String.equal (media_type format) name) formats)

let takes_events req = Option.is_some (Request.preferred [ media_type Events ] req)

(* -- One answer ---------------------------------------------------------------------------- *)

let depends_on_accept = Response.add_header "vary" "accept"

(* As [Kirin.json] does it, with an escape for whatever could be HTML. A page with htmx takes
   every answer for that, and does not look at the media type. *)
let text_of = Kirin.Json.for_script

let as_json ?status format json =
  Response.data ?status ~content_type:(media_type format ^ "; charset=utf-8") (text_of json)
  |> depends_on_accept

(* A client that knows only JSON looks at the status first, and then has nothing to read. For
   the others the media type says that the errors come from here, and from no proxy. *)
let refuse status error = as_json ~status Graphql_json (Error.answer error)
let bad_request status why = refuse status (Error.make ~code:"BAD_REQUEST" why)

let status_of : Refusal.reason -> Http.Status.t = function
  | Unreadable -> `Bad_request
  | No_operation | Invalid | Bad_variables -> `Unprocessable_entity
  | Broken -> `Internal_server_error

(* There is data, and something is missing in it. "GraphQL over HTTP" has chosen this number
   for its own media type. *)
let partial_success = `Code 294

(* -- Server-sent events: the "distinct connections mode" of graphql-sse -------------------- *)

let next json = Sse.event "next" (text_of json)

(* Nothing more comes, so the client does not have to ask again. A browser gives no event
   without data to the page, so it has an empty text. *)
let complete = Sse.event "complete" ""

let as_event json =
  Sse.stream (fun send ->
    send (next json);
    send complete)
  |> depends_on_accept

let as_events req subscribe ctx =
  Sse.stream (fun send ->
    let turn = Eio.Mutex.create () in
    let send event = Eio.Mutex.use_ro turn (fun () -> send event) in
    let run () =
      subscribe ctx (fun json -> send (next json));
      send complete
    in
    (* The client gets no [complete] then, and comes back to the next server. An event that is
       on its way arrives whole. *)
    let until_the_server_stops () =
      Eio.Promise.await (Request.stopping req);
      Eio.Mutex.lock turn
    in
    Eio.Fiber.first run until_the_server_stops)
  |> depends_on_accept

(* -- One request --------------------------------------------------------------------------- *)

let refuse_problem : Asked.problem -> Response.t = function
  | Not_json why -> bad_request `Bad_request why
  | Not_a_request why -> bad_request `Unprocessable_entity why

let answer t req format (asked : Asked.t) =
  (* A client that reads events could not say why another response has failed. *)
  let refuse_operation ({ reason; error } : Refusal.t) =
    match format with
    | Events -> as_event (Error.answer error)
    | Json | Graphql_json -> refuse (status_of reason) error
  in
  match Document.read t.limits ?operation_name:asked.operation_name asked.document with
  | Error refusal -> refuse_operation refusal
  | Ok { kind = Mutation; _ } when Request.meth req <> `POST ->
    bad_request `Method_not_allowed "A mutation has to be a POST"
    |> Response.set_header "allow" "POST"
  | Ok operation -> (
      let introspection = t.introspection and variables = asked.variables in
      match Operation.prepare t.schema ~introspection ~variables operation with
      | Error refusal -> refuse_operation refusal
      | Ok (Once run) -> (
          let answer = run (t.context req) in
          let json = Execution.to_json answer in
          match format, answer.errors with
          | Events, _ -> as_event json
          | Graphql_json, _ :: _ -> as_json ~status:partial_success format json
          | Graphql_json, [] | Json, _ -> as_json format json)
      | Ok (Again_and_again subscribe) ->
        if takes_events req then as_events req subscribe (t.context req)
        else
          bad_request `Not_acceptable
            "The answers to a subscription come as text/event-stream, and Accept does not have it")

(* -- An array of requests ------------------------------------------------------------------ *)

let answer_all t req requests =
  let limit = t.limits.batch in
  if limit < 1 then
    bad_request `Unprocessable_entity "This server takes one request at a time, and no array"
  else if requests = [] then bad_request `Unprocessable_entity "The array has no request"
  else if List.compare_length_with requests limit > 0 then
    bad_request `Unprocessable_entity
      (Printf.sprintf "An array can have at most %d requests" limit)
  else
    let ctx = lazy (t.context req) in
    let answer json =
      match Asked.of_json json with
      | Error (Not_json why | Not_a_request why) ->
        Error.answer (Error.make ~code:"BAD_REQUEST" why)
      | Ok asked ->
        Operation.answer t.schema t.limits ~introspection:t.introspection
          ~context:(fun () -> Lazy.force ctx)
          asked
    in
    (* One after the other, in their order: a mutation may count on the one before it. *)
    let answers = List.fold_left (fun answers json -> answer json :: answers) [] requests in
    as_json Json (`List (List.rev answers))

(* -- Any request --------------------------------------------------------------------------- *)

let with_format req answer =
  match wanted req with
  | Some format -> answer format
  | None ->
    bad_request `Not_acceptable
      ("Accept has none of the media types "
       ^ String.concat ", " (List.map media_type formats))

let handler ?(limits = Limits.default) ?(introspection = true) ~context schema =
  let t = { schema; limits; introspection; context } in
  fun req ->
    match Request.meth req with
    | `GET | `HEAD ->
      with_format req (fun format ->
        match Asked.of_query req with
        | Ok asked -> answer t req format asked
        | Error problem -> refuse_problem problem)
    | `POST ->
      (* A form of another site can send this body with another type, and the cookies of the
         user with it. For this type a browser asks first. *)
      if Request.media_type req <> Some (media_type Json) then
        bad_request `Unsupported_media_type "The Content-Type has to be application/json"
        |> Response.set_header "accept" (media_type Json)
      else
        with_format req (fun format ->
          match Request.json_body req with
          | Error error ->
            bad_request `Bad_request ("The body is not JSON: " ^ Kirin.Json.error_message error)
          | Ok (`List requests) -> answer_all t req requests
          | Ok json -> (
              match Asked.of_json json with
              | Ok asked -> answer t req format asked
              | Error problem -> refuse_problem problem))
    | _ ->
      bad_request `Method_not_allowed "A request has to be a GET or a POST"
      |> Response.set_header "allow" "GET, HEAD, POST"
