module Response = Kirin.Response
module Schema = Kirin.Schema

let ( let* ) = Result.bind

type 'a t = {
  now : unit -> int;
  cookie : Kirin.Cookie.t;
  store : Session_store.t;
  idle : int;
  lifetime : int;
  to_json : 'a -> Yojson.Safe.t;
  schema : 'a Schema.t;
  purpose : string;
}

let default_cookie = Kirin.Cookie.make "__Host-session"

let create ?clock ?(cookie = default_cookie) ~store ~idle ~lifetime ~to_json schema purpose =
  if idle <= 0 || lifetime <= 0 then
    invalid_arg "Session.create: idle and lifetime have to be positive";
  let seconds =
    match clock with
    | Some clock -> fun () -> Eio.Time.now clock
    | None -> Kirin.Time_compat.now
  in
  let now () = int_of_float (seconds ()) in
  { now; cookie; store; idle; lifetime; to_json; schema; purpose }

(* {1 What the store gets} *)

let id_bytes = 32

(* What the browser has. *)
let new_id () = Kirin.Secure_random.random_base64url id_bytes

(* Each text goes in after its length. Without that, "a" with the id "bc" would be "ab"
   with the id "c", and a client can send any id. *)
let key_of_id t id =
  [ t.purpose; id ]
  |> List.concat_map (fun text -> [ string_of_int (String.length text); ":"; text ])
  |> Digestif.SHA256.digestv_string
  |> Digestif.SHA256.to_hex

(* The data stay as they are in the store, so that noting the use of a session cannot
   change them: another release may have written a field that this one does not know. *)
type stored = { started_at : int; used_at : int; data : Yojson.Safe.t }

let stored_schema =
  Schema.(
    obj
      (let+ started_at = field "started_at" (int ())
       and+ used_at = field "used_at" (int ())
       and+ data = field "data" json in
       { started_at; used_at; data }))

let ends_at t { started_at; used_at; data = _ } =
  let after time seconds = if seconds > max_int - time then max_int else time + seconds in
  min (after started_at t.lifetime) (after used_at t.idle)

(* What is stored, and what the schema makes of the data. *)
let read t text =
  let decode schema json =
    Result.map_error Log_text.schema_errors (Schema.decode schema json)
  in
  let* json = Result.map_error Kirin.Json.error_message (Kirin.Json.parse text) in
  let* stored = decode stored_schema json in
  let* data = decode t.schema stored.data in
  Ok (stored, data)

let entry t ~version ({ started_at; used_at; data } as stored) =
  let value =
    Yojson.Safe.to_string
      (`Assoc [ ("started_at", `Int started_at); ("used_at", `Int used_at); ("data", data) ])
  in
  { Session_store.value; version; expires_at = ends_at t stored }

(* With data that the application has given. *)
let new_entry t ~version ~started_at ~now data =
  let stored = { started_at; used_at = now; data = t.to_json data } in
  let refuse why = invalid_arg ("Session: the schema refuses what to_json has made: " ^ why) in
  match entry t ~version stored with
  (* Yojson 3 does not write a [nan], and Yojson 2 writes one that nobody can read. *)
  | exception Yojson.Json_error why -> refuse why
  | entry -> (
    match read t entry.Session_store.value with
    | Ok _ -> entry
    | Error why -> refuse why)

(* {1 One session} *)

type 'a found = { key : string; version : int; expires_at : int; stored : stored; data : 'a }

let current_key t req = Option.map (key_of_id t) (Kirin.Cookie.get t.cookie req)

let find t req ~now =
  match current_key t req with
  | None -> Ok None
  | Some key -> (
    let* entry = t.store.find key in
    match entry with
    | Some { Session_store.value; version; expires_at } when now < expires_at -> (
      match read t value with
      | Ok (stored, data) when now < ends_at t stored ->
        Ok (Some { key; version; expires_at; stored; data })
      | Ok _ -> Ok None
      (* It stays in the store: a server with another release can still read it. *)
      | Error why ->
        Kirin.Logger.warn "A session does not fit its schema any more: %s" why;
        Ok None)
    | Some _ | None -> Ok None)

let unavailable why =
  Kirin.Logger.error "The session store cannot answer: %s" why;
  Response.problem `Service_unavailable ~detail:"Please try again later."

(* {1 Reading} *)

(* A request that comes sooner after the last noted one is not noted. *)
let noted_part_of_idle = 10

let note_use t { key; version; expires_at; stored; data = _ } ~now =
  (* A release with shorter times has written it. The store would forget it too early. *)
  let ends_too_early = expires_at < ends_at t stored in
  if ends_too_early || now - stored.used_at >= t.idle / noted_part_of_idle then
    match t.store.replace key ~version (entry t ~version { stored with used_at = now }) with
    (* [false]: another request has changed the session, and noted its own time. *)
    | Ok (true | false) -> ()
    | Error why -> Kirin.Logger.warn "The use of a session was not noted: %s" why

let check t =
  let credentials = [ Kirin.Api.Cookie (Kirin.Cookie.name t.cookie) ] in
  Auth.make ~credentials ~reads:[ "Cookie" ] ~challenge:("Cookie", []) (fun req ->
    let now = t.now () in
    match find t req ~now with
    | Error why -> Error (Auth.Answer (unavailable why))
    | Ok None -> Error Auth.Unknown
    | Ok (Some found) ->
      note_use t found ~now;
      Ok found.data)

(* {1 Changing} *)

let remove_current t req = Option.fold (current_key t req) ~none:(Ok ()) ~some:t.store.remove

(* A new session in the place of the one that [req] has. The result is its id. *)
let replace_session t req ~now data =
  let id = new_id () in
  let entry = new_entry t ~version:1 ~started_at:now ~now data in
  let* () = remove_current t req in
  let* () = t.store.add ~now (key_of_id t id) entry in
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
    let data, result = change initial in
    match replace_session t req ~now data with
    | Ok id -> with_cookie t id (respond (Some result))
    | Error why -> unavailable why)
  | Ok (Some { key; version; stored; data; expires_at = _ }), _ -> (
    let data, result = change data in
    let entry = new_entry t ~version:(version + 1) ~started_at:stored.started_at ~now data in
    match t.store.replace key ~version entry with
    | Ok true -> Not_shared.unless_stated (respond (Some result))
    (* Another request was faster. *)
    | Ok false -> update ?initial t req change respond
    | Error why -> unavailable why)

let stop t req resp =
  match remove_current t req with
  | Ok () -> Kirin.Cookie.delete t.cookie resp |> Not_shared.always
  | Error why -> unavailable why
