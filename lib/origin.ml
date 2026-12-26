type t =
  | Null
  | Origin of { scheme : string; authority : string }

let null = Null

(* The port that a browser leaves out. *)
let usual_port = function
  | "https:" -> Some ":443"
  | "http:" -> Some ":80"
  | _ -> None

let without_usual_port scheme authority =
  match usual_port scheme with
  | Some suffix when String.ends_with ~suffix authority ->
    String.sub authority 0 (String.length authority - String.length suffix)
  | Some _ | None -> authority

let parse text =
  match String.split_on_char '/' (String.lowercase_ascii text) with
  | [ "null" ] -> Some Null
  | [ scheme; ""; authority ]
    when String.ends_with ~suffix:":" scheme
         && Kirin_http.Target.is_authority authority
         (* A host name could have one, but whoever writes it means a wildcard. *)
         && not (String.contains authority '*') ->
    Some (Origin { scheme; authority = without_usual_port scheme authority })
  | _ -> None

let equal a b =
  match a, b with
  | Null, Null -> true
  | Origin a, Origin b ->
    String.equal a.scheme b.scheme && String.equal a.authority b.authority
  | Null, Origin _ | Origin _, Null -> false

let names_host origin headers =
  match origin, Http.Header.get headers "host" with
  | Origin { scheme; authority }, Some host ->
    String.equal authority (without_usual_port scheme (String.lowercase_ascii host))
  | Origin _, None | Null, _ -> false
