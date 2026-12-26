(* What tools, resources and prompts give to a client. *)

type members = (string * Yojson.Safe.t) list

(* A part of a result, or of a message. *)
type t = members

(* What a resource holds. *)
type document = { mime : string option; data : string * Yojson.Safe.t }
type message = { role : string; content : t }

(* The member [name], if there is a value. *)
let optional name = function None -> [] | Some value -> [ (name, `String value) ]

(* JSON is UTF-8. A client could not read an answer with anything else in it, and
   nobody would know which tool it came from. *)
let check_utf_8 ~fn text =
  if not (String.is_valid_utf_8 text) then invalid_arg (Printf.sprintf "Mcp.%s: the text is not UTF-8" fn)

let base64 bytes : Yojson.Safe.t = `String (Base64.encode_string bytes)

let text text : t =
  check_utf_8 ~fn:"text" text;
  [ ("type", `String "text"); ("text", `String text) ]

let media kind ~mime bytes : t = [ ("type", `String kind); ("data", base64 bytes); ("mimeType", `String mime) ]
let image ~mime bytes = media "image" ~mime bytes
let audio ~mime bytes = media "audio" ~mime bytes

let document ?mime text =
  check_utf_8 ~fn:"document" text;
  { mime; data = ("text", `String text) }

let binary ?mime bytes = { mime; data = ("blob", base64 bytes) }

(* [mime] is for a document that does not have its own. *)
let document_to_json ?mime ~uri document : Yojson.Safe.t =
  let mime = match document.mime with Some _ as own -> own | None -> mime in
  `Assoc ((("uri", `String uri) :: optional "mimeType" mime) @ [ document.data ])

let embed ~uri document : t = [ ("type", `String "resource"); ("resource", document_to_json ~uri document) ]

let link ?title ?description ?mime ~name uri : t =
  [ ("type", `String "resource_link"); ("uri", `String uri); ("name", `String name) ]
  @ optional "title" title @ optional "description" description @ optional "mimeType" mime

let user content = { role = "user"; content }
let assistant content = { role = "assistant"; content }
let to_json content : Yojson.Safe.t = `Assoc content

let message_to_json { role; content } : Yojson.Safe.t =
  `Assoc [ ("role", `String role); ("content", to_json content) ]
