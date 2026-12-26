let other = "_OTHER"

let method_of_head (head : Kirin_http.Head.t) =
  match head.meth with
  | (`GET | `HEAD | `POST | `PUT | `DELETE | `CONNECT | `OPTIONS | `TRACE | `PATCH) as meth ->
    Http.Method.to_string meth
  | `Other "QUERY" -> "QUERY"
  | `Other _ -> other

let method_ ({ head; _ } : Finished.t) = Option.fold head ~none:other ~some:method_of_head

let error_type ({ ending; status; _ } : Finished.t) =
  match ending, Option.map Http.Status.to_int status with
  | Whole, Some status when status >= 500 -> Some (string_of_int status)
  | Whole, (Some _ | None) -> None
  | (Cut | Stalled | Client_left | Stopped), _ -> Some (Finished.ending_to_string ending)

let error (request : Finished.t) =
  match request.ending with
  | Client_left -> None
  | Whole | Cut | Stalled | Stopped -> error_type request

let name (request : Finished.t) =
  let meth = method_ request in
  let verb = if meth = other then "HTTP" else meth in
  Option.fold request.route ~none:verb ~some:(fun route -> verb ^ " " ^ route)

let attributes ({ head; route; status; client; _ } as request : Finished.t) =
  let meth = method_ request in
  let value name value = Option.map (fun value -> (name, value)) value in
  let text name text = value name (Option.map (fun text -> `String text) text) in
  let original (head : Kirin_http.Head.t) =
    if meth = other then Some (Asked_for.meth head.meth) else None
  in
  List.filter_map Fun.id
    [
      text "http.request.method" (Some meth);
      text "http.request.method_original" (Option.bind head original);
      text "url.path" (Option.map Asked_for.path head);
      text "network.protocol.version" (Option.map Asked_for.version head);
      text "http.route" route;
      value "http.response.status_code"
        (Option.map (fun status -> `Int (Http.Status.to_int status)) status);
      text "client.address" (Option.map Ip.to_string client);
      text "error.type" (error_type request);
    ]
