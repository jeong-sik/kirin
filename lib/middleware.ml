(** Middleware module - Handler composition *)

(** Middleware type: transforms a handler into another handler *)
type t = Router.handler -> Router.handler

(** Identity middleware - does nothing *)
let id : t = fun handler -> handler

(** Compose two middlewares *)
let compose (m1 : t) (m2 : t) : t =
  fun handler -> m1 (m2 handler)

(** Compose a list of middlewares (left to right application) *)
let pipeline middlewares =
  List.fold_right compose middlewares id

(** Apply middleware to a handler - same as function application *)
let apply (mw : t) (handler : Router.handler) = mw handler

(** Infix operator for middleware composition (same as @@) *)
let ( >> ) = compose

let on_response change : t = fun handler req ->
  let fail exn backtrace =
    let response = change req (Failures.answer req exn backtrace) in
    Request.Private.set_failure (Some (exn, response)) req;
    Printexc.raise_with_backtrace exn backtrace
  in
  (* When somebody tries the handler again, the same exception is another failure. *)
  Request.Private.set_failure None req;
  match Request.Private.within_its_time handler req with
  | Ok response -> change req response
  | Error `Timeout -> fail Failures.Too_slow (Printexc.get_callstack 0)
  | exception exn ->
    let backtrace = Printexc.get_raw_backtrace () in
    if Failures.is_cancelled () then Printexc.raise_with_backtrace exn backtrace
    else fail exn backtrace

(** Logger middleware - logs request and response *)
let logger : t = fun handler req ->
  let start_time = Unix.gettimeofday () in
  let meth = Http.Method.to_string (Request.meth req) in
  let path = Request.path req in
  Logger.info "%s %s" meth path;
  let log _ response =
    let elapsed = Unix.gettimeofday () -. start_time in
    let status = Http.Status.to_int (Response.status response) in
    Logger.info "%s %s -> %d (%.3fms)" meth path status (elapsed *. 1000.0);
    response
  in
  on_response log handler req

let time_limit seconds : t =
  (* This way round, NaN is refused too. *)
  if not (seconds > 0.) then invalid_arg "Kirin.time_limit: the time is not more than 0";
  fun handler req ->
    Request.set_time_limit seconds req;
    handler req

(* There may be several of these, and each says something of its own. *)
let is_kept name =
  match String.lowercase_ascii name with
  | "set-cookie" | "vary" -> true
  | _ -> false

let on_problem page : t = on_response @@ fun req response ->
  match Response.body response with
  | String _ | Stream _ | Upgrade _ -> response
  | Problem problem ->
    let page : Response.t = page req (Response.status response) problem in
    (* What the handler and the middlewares have said stays: Allow, Retry-After,
       the headers of CORS. *)
    let is_said_again name = Http.Header.mem page.headers name && not (is_kept name) in
    let before =
      List.filter
        (fun (name, _) -> not (is_said_again name))
        (Http.Header.to_list (Response.headers response))
    in
    { response with
      headers = Http.Header.of_list (before @ Http.Header.to_list page.headers);
      body = page.body }

(** CORS middleware *)
type cors_config = {
  origins : string list;  (* Allowed origins, or ["*"] for any *)
  methods : string list;
  headers : string list;
  credentials : bool;
  max_age : int option;
}

let default_cors_config = {
  origins = ["*"];
  methods = ["GET"; "POST"; "PUT"; "PATCH"; "DELETE"; "OPTIONS"];
  headers = ["Content-Type"; "Authorization"; "X-Requested-With"];
  credentials = false;
  max_age = Some 86400;
}

let cors ?(config = default_cors_config) () : t = fun handler req ->
  let origin = Request.header "origin" req in
  let is_preflight = Request.meth req = `OPTIONS in

  let add_cors_headers resp =
    (* Determine the Allow-Origin value.
       - Never reflect an empty or missing Origin.
       - credentials:true + wildcard origins is invalid per the CORS spec;
         we only reflect the concrete origin when it matches the allow-list.
       - When origin is not allowed, return None so no CORS headers are added. *)
    let origin_value =
      match origin with
      | None | Some "" ->
        (* No Origin header: only send "*" when credentials are off and
           origins are wildcard. Otherwise, deny. *)
        if config.credentials then None
        else (match config.origins with ["*"] -> Some "*" | _ -> None)
      | Some o ->
        (match config.origins with
         | ["*"] -> Some o  (* Always reflect concrete origin, never "*" with a real Origin *)
         | origins -> if List.mem o origins then Some o else None)
    in
    match origin_value with
    | None ->
      (* Origin not allowed: do not add any CORS headers.
         Add common non-CORS headers (methods, max-age) only on preflight. *)
      resp
    | Some ov ->
      let resp = resp
        |> Response.with_header "Access-Control-Allow-Origin" ov
        |> Response.with_header "Access-Control-Allow-Methods" (String.concat ", " config.methods)
        |> Response.with_header "Access-Control-Allow-Headers" (String.concat ", " config.headers)
      in
      (* When reflecting a specific origin (not "*"), add Vary: Origin
         to prevent cache poisoning. *)
      let resp =
        if ov <> "*" then Response.with_header "Vary" "Origin" resp else resp
      in
      (* credentials:true must never be combined with Allow-Origin: "*" *)
      let resp =
        if config.credentials && ov <> "*"
        then Response.with_header "Access-Control-Allow-Credentials" "true" resp
        else resp
      in
      (match config.max_age with
       | Some age -> Response.with_header "Access-Control-Max-Age" (string_of_int age) resp
       | None -> resp)
  in

  if is_preflight then
    Response.empty `No_content |> add_cors_headers
  else
    on_response (fun _ response -> add_cors_headers response) handler req

(** Set custom headers middleware *)
let with_headers hs : t = on_response (fun _ response -> Response.with_headers hs response)

(** Timing header middleware *)
let timing : t = fun handler req ->
  let start = Unix.gettimeofday () in
  let say _ response =
    let elapsed = Unix.gettimeofday () -. start in
    Response.with_header "X-Response-Time" (Printf.sprintf "%.3fms" (elapsed *. 1000.0)) response
  in
  on_response say handler req
