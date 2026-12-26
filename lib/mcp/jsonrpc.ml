type id = [ `Int of int | `Intlit of string | `String of string ]
type params = (string * Yojson.Safe.t) list

type message =
  | Request of { id : id; meth : string; params : params }
  | Notification of { meth : string; params : params }

type code =
  | Parse_error
  | Invalid_request
  | Method_not_found
  | Invalid_params
  | Internal_error
  | Resource_not_found
  | Header_mismatch
  | Unsupported_version

type error = { code : code; message : string; data : Yojson.Safe.t option }
type reply = ((string * Yojson.Safe.t) list, error) result

let error ?data code message = { code; message; data }

let number_of = function
  | Parse_error -> -32700
  | Invalid_request -> -32600
  | Method_not_found -> -32601
  | Invalid_params -> -32602
  | Internal_error -> -32603
  | Resource_not_found -> -32002
  | Header_mismatch -> -32020
  | Unsupported_version -> -32022

(* Reading *)

let id_of : Yojson.Safe.t -> id option = function
  | (`Int _ | `Intlit _ | `String _) as id -> Some id
  | _ -> None

let named id meth params =
  match id with
  | None -> Notification { meth; params }
  | Some id -> Request { id; meth; params }

let message_of members =
  let member name = List.assoc_opt name members in
  let refuse id why = Error (id, error Invalid_request ("Invalid request: " ^ why)) in
  match member "method", member "id" with
  (* Perhaps an answer. Its id is one that the client has got from somebody
     else, so it must not come back with the error. *)
  | None, id -> refuse (Option.bind id id_of) "there is no method"
  | Some _, Some id when Option.is_none (id_of id) ->
    refuse None "the id has to be a string or a whole number"
  | Some (`String meth), id -> (
    let id = Option.bind id id_of in
    match member "jsonrpc", member "params" with
    | Some (`String "2.0"), None -> Ok (named id meth [])
    | Some (`String "2.0"), Some (`Assoc params) -> Ok (named id meth params)
    | Some (`String "2.0"), Some _ -> refuse id "params has to be an object"
    | _, _ -> refuse id "jsonrpc has to be \"2.0\"")
  | Some _, id -> refuse (Option.bind id id_of) "the method has to be a string"

let read text =
  match Kirin.Json.parse text with
  | Error e -> Error (None, error Parse_error ("Parse error: " ^ Kirin.Json.error_message e))
  | Ok (`Assoc members) -> message_of members
  | Ok (`List _) -> Error (None, error Invalid_request "Invalid request: only one message at a time")
  | Ok _ -> Error (None, error Invalid_request "Invalid request: a message is an object")

(* Writing *)

let version : string * Yojson.Safe.t = ("jsonrpc", `String "2.0")
let member_of id = ("id", (id : id :> Yojson.Safe.t))

let failure id { code; message; data } : Yojson.Safe.t =
  let id = match id with None -> [] | Some id -> [ member_of id ] in
  let data = match data with None -> [] | Some data -> [ ("data", data) ] in
  let error = [ ("code", `Int (number_of code)); ("message", `String message) ] @ data in
  `Assoc ((version :: id) @ [ ("error", `Assoc error) ])

let response id : reply -> Yojson.Safe.t = function
  | Ok members -> `Assoc [ version; member_of id; ("result", `Assoc members) ]
  | Error error -> failure (Some id) error

let notification meth params : Yojson.Safe.t =
  `Assoc [ version; ("method", `String meth); ("params", `Assoc params) ]
