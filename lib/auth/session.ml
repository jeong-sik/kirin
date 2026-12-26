module Response = Kirin.Response
module Schema = Kirin.Schema

let ( let* ) = Result.bind

type 'a stored = { started_at : int; used_at : int; data : 'a }

type 'a t = {
  now : unit -> int;
  cookie : Kirin.Cookie.t;
  store : Session_store.t;
  idle : int;
  lifetime : int;
  to_json : 'a -> Yojson.Safe.t;
  schema : 'a stored Schema.t;
}

let default_cookie = Kirin.Cookie.make "__Host-session"

let create ?clock ?(cookie = default_cookie) ~store ~idle ~lifetime ~to_json data =
  if idle <= 0 || lifetime <= 0 then
    invalid_arg "Session.create: idle and lifetime have to be positive";
  let seconds =
    match clock with
    | Some clock -> fun () -> Eio.Time.now clock
    | None -> Kirin.Time_compat.now
  in
  let schema =
    Schema.(
      obj
        (let+ started_at = field "started_at" (int ())
         and+ used_at = field "used_at" (int ())
         and+ data = field "data" data in
         { started_at; used_at; data }))
  in
  { now = (fun () -> int_of_float (seconds ())); cookie; store; idle; lifetime; to_json; schema }

(* {1 What the store gets} *)

let id_bytes = 32

(* What the browser has. *)
let new_id () = Kirin.Secure_random.random_base64url id_bytes
let key_of_id id = Digestif.SHA256.(to_hex (digest_string id))

let ends_at t stored =
  let after time seconds = if seconds > max_int - time then max_int else time + seconds in
  min (after stored.started_at t.lifetime) (after stored.used_at t.idle)

let read t text =
  let* json = Result.map_error Kirin.Json.error_message (Kirin.Json.parse text) in
  Result.map_error Log_text.schema_errors (Schema.decode t.schema json)

let entry t ~version stored =
  let value =
    Yojson.Safe.to_string
      (`Assoc
        [
          ("started_at", `Int stored.started_at);
          ("used_at", `Int stored.used_at);
          ("data", t.to_json stored.data);
        ])
  in
  match read t value with
  | Ok _ -> { Session_store.value; version; expires_at = ends_at t stored }
  | Error why -> invalid_arg ("Session: the schema refuses what to_json has made: " ^ why)

(* {1 One session} *)

type 'a found = { key : string; version : int; stored : 'a stored }

let current_key t req = Option.map key_of_id (Kirin.Cookie.get t.cookie req)

let find t req ~now =
  match current_key t req with
  | None -> Ok None
  | Some key ->
    let* entry = t.store.find key in
    Ok
      (Option.bind entry (fun { Session_store.value; version; expires_at = _ } ->
         match read t value with
         | Ok stored when now < ends_at t stored -> Some { key; version; stored }
         | Ok _ -> None
         | Error why ->
           Kirin.Logger.warn "A session does not fit its schema any more: %s" why;
           None))

let unavailable why =
  Kirin.Logger.error "The session store cannot answer: %s" why;
  Response.text ~status:`Service_unavailable "Please try again later" |> Not_shared.always

(* {1 Reading} *)

(* A request that comes sooner after the last noted one is not noted. *)
let noted_part_of_idle = 10

let note_use t { key; version; stored } ~now =
  if now - stored.used_at >= t.idle / noted_part_of_idle then
    match t.store.replace key ~version (entry t ~version { stored with used_at = now }) with
    (* [false]: another request has changed the session, and noted its own time. *)
    | Ok (true | false) -> ()
    | Error why -> Kirin.Logger.warn "The use of a session was not noted: %s" why

let check t =
  Auth.make ~reads:[ "Cookie" ] ~challenge:("Cookie", []) (fun req ->
    let now = t.now () in
    match find t req ~now with
    | Error why -> Error (Auth.Answer (unavailable why))
    | Ok None -> Error Auth.Unknown
    | Ok (Some found) ->
      note_use t found ~now;
      Ok found.stored.data)

(* {1 Changing} *)

let remove_current t req = Option.fold (current_key t req) ~none:(Ok ()) ~some:t.store.remove

(* A new session in the place of the one that [req] has. The result is its id. *)
let replace_session t req ~now data =
  let id = new_id () in
  let entry = entry t ~version:1 { started_at = now; used_at = now; data } in
  let* () = remove_current t req in
  let* () = t.store.add ~now (key_of_id id) entry in
  Ok id

let with_cookie t id resp = Kirin.Cookie.set t.cookie id resp |> Not_shared.always

let start t req data resp =
  match replace_session t req ~now:(t.now ()) data with
  | Ok id -> with_cookie t id resp
  | Error why -> unavailable why

let rec update ?initial t req change respond =
  let now = t.now () in
  match find t req ~now, initial with
  | Error why, _ -> unavailable why
  | Ok None, None -> Not_shared.unless_stated (respond None)
  | Ok None, Some initial -> (
    let data = change initial in
    match replace_session t req ~now data with
    | Ok id -> with_cookie t id (respond (Some data))
    | Error why -> unavailable why)
  | Ok (Some { key; version; stored }), _ -> (
    let data = change stored.data in
    let entry = entry t ~version:(version + 1) { stored with used_at = now; data } in
    match t.store.replace key ~version entry with
    | Ok true -> Not_shared.unless_stated (respond (Some data))
    (* Another request was faster. *)
    | Ok false -> update ?initial t req change respond
    | Error why -> unavailable why)

let stop t req resp =
  match remove_current t req with
  | Ok () -> Kirin.Cookie.delete t.cookie resp |> Not_shared.always
  | Error why -> unavailable why
