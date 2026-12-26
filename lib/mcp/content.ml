(* What tools, resources and prompts give to a client. *)

type members = (string * Yojson.Safe.t) list

(* A part of a result, or of a message. *)
type t = members

(* What a resource holds. [mime] is one member, or none. *)
type document = { mime : members; data : string * Yojson.Safe.t }
type message = { role : string; content : t }

(* A text that [fn] got from the application. JSON is UTF-8: a client could not
   read an answer with anything else in it, and nobody would know where it came
   from. *)
let checked ~fn name text =
  if not (String.is_valid_utf_8 text) then
    invalid_arg (Printf.sprintf "Mcp.%s: the %s is not UTF-8" fn name);
  text

(* The same as a member. *)
let string ~fn name text : string * Yojson.Safe.t = (name, `String (checked ~fn name text))

let optional ~fn name text = Option.to_list (Option.map (string ~fn name) text)
let base64 bytes : Yojson.Safe.t = `String (Base64.encode_string bytes)
let text text : t = [ ("type", `String "text"); string ~fn:"text" "text" text ]

let media kind ~mime bytes : t =
  [ ("type", `String kind); ("data", base64 bytes); string ~fn:kind "mimeType" mime ]

let image ~mime bytes = media "image" ~mime bytes
let audio ~mime bytes = media "audio" ~mime bytes

let document ?mime text =
  let fn = "document" in
  { mime = optional ~fn "mimeType" mime; data = string ~fn "text" text }

let binary ?mime bytes = { mime = optional ~fn:"binary" "mimeType" mime; data = ("blob", base64 bytes) }

(* [mime] is for a document that does not have its own. *)
let document_to_json ~fn ?mime ~uri document : Yojson.Safe.t =
  let mime = match document.mime with [] -> optional ~fn "mimeType" mime | own -> own in
  `Assoc ((string ~fn "uri" uri :: mime) @ [ document.data ])

let embed ~uri document : t =
  [ ("type", `String "resource"); ("resource", document_to_json ~fn:"embed" ~uri document) ]

let link ?title ?description ?mime ~name uri : t =
  let fn = "link" in
  [ ("type", `String "resource_link"); string ~fn "uri" uri; string ~fn "name" name ]
  @ optional ~fn "title" title @ optional ~fn "description" description @ optional ~fn "mimeType" mime

let user content = { role = "user"; content }
let assistant content = { role = "assistant"; content }
let to_json content : Yojson.Safe.t = `Assoc content

let message_to_json { role; content } : Yojson.Safe.t =
  `Assoc [ ("role", `String role); ("content", to_json content) ]
