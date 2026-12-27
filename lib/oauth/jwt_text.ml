let ( let* ) = Result.bind

type error =
  | Malformed
  | Repeated of string
  | Critical of string list
  | No_key
  | Wrong_signature
  | Wrong_type
  | Wrong_issuer
  | Wrong_audience
  | No_expiry
  | Expired
  | Not_yet_valid
  | Wrong_claims of Kirin.Schema.Error.t list

let one_line = String.map (function '\000' .. '\031' | '\127' -> ' ' | c -> c)

type members = (string * Yojson.Safe.t) list
type t = { header : members; payload : string; signed : string; signature : string }

let alphabet = Base64.uri_safe_alphabet
let encode bytes = Base64.encode_string ~pad:false ~alphabet bytes

(* [Base64.decode] drops what is left over at the end of a cut text. *)
let decode text =
  match Base64.decode ~pad:false ~alphabet text with
  | Ok bytes when String.equal (encode bytes) text -> Some bytes
  | Ok _ | Error (`Msg _) -> None

let repeated_name members =
  let rec twice = function
    | a :: (b :: _ as rest) -> if String.equal a b then Some a else twice rest
    | [ _ ] | [] -> None
  in
  twice (List.sort String.compare (List.map fst members))

(* A JSON object in base64url. *)
let read part =
  let* json = Option.to_result (decode part) ~none:Malformed in
  match Kirin.Json.parse json with
  | Ok (`Assoc members) -> (
    match repeated_name members with
    | Some name -> Error (Repeated name)
    | None -> Ok members)
  | Ok _ | Error _ -> Error Malformed

(* RFC 7515 section 4.1.11. *)
let check_critical header =
  match List.assoc_opt "crit" header with
  | None -> Ok ()
  | Some (`List names) ->
    Error (Critical (List.map (function `String name -> name | json -> Yojson.Safe.to_string json) names))
  | Some _ -> Error Malformed

let parse token =
  match String.split_on_char '.' token with
  | [ header; payload; signature ] ->
    let signed = header ^ "." ^ payload in
    let* header = read header in
    let* () = check_critical header in
    Ok { header; payload; signed; signature }
  | _ -> Error Malformed

let claims t = read t.payload

let text name members =
  match List.assoc_opt name members with
  | Some (`String text) -> Some text
  | Some _ | None -> None

(* A member that is not a text is nobody: "". *)
let audiences claims =
  match List.assoc_opt "aud" claims with
  | Some (`String audience) -> [ audience ]
  | Some (`List audiences) -> List.map (function `String audience -> audience | _ -> "") audiences
  | Some _ | None -> []

(* Seconds since 1970, also with a fraction (RFC 7519 section 2). *)
let time name claims =
  match List.assoc_opt name claims with
  | None -> Ok None
  | Some (`Int seconds) -> Ok (Some (float_of_int seconds))
  | Some (`Float seconds) -> Ok (Some seconds)
  | Some _ -> Error Malformed

let check ~now ~leeway ~require_exp ~issuer ~is_audience claims =
  let leeway = float_of_int leeway in
  let* expires = time "exp" claims in
  let* starts = time "nbf" claims in
  if not (Option.equal String.equal (text "iss" claims) (Some issuer)) then Error Wrong_issuer
  else if not (is_audience (audiences claims)) then Error Wrong_audience
  else
    match expires, starts with
    | None, (Some _ | None) when require_exp -> Error No_expiry
    | Some expires, (Some _ | None) when now >= expires +. leeway -> Error Expired
    | (Some _ | None), Some starts when now < starts -. leeway -> Error Not_yet_valid
    | (Some _ | None), (Some _ | None) -> Ok ()
