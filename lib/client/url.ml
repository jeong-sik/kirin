type scheme = [ `Http | `Https ]
type host = Name of string | Address of Eio.Net.Ipaddr.v4v6

type t = {
  scheme : scheme;
  host : host;
  port : int;
  path : string;
  query : string option;
}

type error =
  | Bad_scheme
  | User_info
  | Bad_host
  | Bad_port
  | Bad_character of { at : int }
  | Dot_segment

let error_to_string = function
  | Bad_scheme -> "the URL does not begin with http:// or https://"
  | User_info -> "the URL has a user name in front of the host"
  | Bad_host -> "the URL has no valid host"
  | Bad_port -> "the URL has no valid port"
  | Bad_character { at } -> Printf.sprintf "byte %d of the URL has to be percent-encoded" at
  | Dot_segment -> "the path of the URL has a \".\" or \"..\" segment"

let ( let* ) = Result.bind

let is_digit = function '0' .. '9' -> true | _ -> false
let is_hex_digit = function '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true | _ -> false

(* Percent-encoding *)

let percent_encode ~stays text =
  if String.for_all stays text then text
  else begin
    let encoded = Buffer.create (2 * String.length text) in
    String.iter
      (fun c ->
        if stays c then Buffer.add_char encoded c
        else Buffer.add_string encoded (Printf.sprintf "%%%02X" (Char.code c)))
      text;
    Buffer.contents encoded
  end

(* RFC 3986 §2.3: the characters that never mean anything but themselves. *)
let is_unreserved = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '.' | '_' | '~' -> true
  | _ -> false

let encode = percent_encode ~stays:is_unreserved

let encode_fields fields =
  String.concat "&" (List.map (fun (name, value) -> encode name ^ "=" ^ encode value) fields)

let is_ascii c = c < '\x80'
let encode_what_is_not_ascii = percent_encode ~stays:is_ascii

(* Writing *)

let usual_port = function `Http -> 80 | `Https -> 443
let scheme_to_string = function `Http -> "http" | `Https -> "https"

let host_to_string = function
  | Name name -> name
  | Address address -> (
      match Ipaddr.of_octets_exn (address :> string) with
      | V4 address -> Ipaddr.V4.to_string address
      | V6 address -> "[" ^ Ipaddr.V6.to_string address ^ "]")

let authority t =
  let host = host_to_string t.host in
  if t.port = usual_port t.scheme then host else Printf.sprintf "%s:%d" host t.port

let target t =
  match t.query with
  | None -> t.path
  | Some query -> t.path ^ "?" ^ query

let origin t = scheme_to_string t.scheme ^ "://" ^ authority t
let to_string t = origin t ^ target t
let same_origin a b = a.host = b.host && a.port = b.port

let add_query fields t =
  match fields, t.query with
  | [], _ -> t
  | _ :: _, (None | Some "") -> { t with query = Some (encode_fields fields) }
  | _ :: _, Some query -> { t with query = Some (query ^ "&" ^ encode_fields fields) }

(* Reading *)

(* The first position from [start] on whose character is in [wanted], or the end. *)
let find text ~start wanted =
  let rec go i = if i >= String.length text || wanted text.[i] then i else go (i + 1) in
  go start

let between text start stop = String.sub text start (stop - start)
let from text start = between text start (String.length text)

let is_blank_or_control c = c <= ' ' || c = '\x7f'

let refuse text wanted =
  let at = find text ~start:0 wanted in
  if at < String.length text then Error (Bad_character { at }) else Ok ()

(* The scheme, and the position of the host. *)
let read_scheme text =
  let has prefix =
    let length = String.length prefix in
    String.length text >= length && String.lowercase_ascii (String.sub text 0 length) = prefix
  in
  let http = "http://" and https = "https://" in
  if has http then Ok (`Http, String.length http)
  else if has https then Ok (`Https, String.length https)
  else Error Bad_scheme

(* Four numbers up to 255. A number that begins with a 0 is octal for some programs,
   so that is no address. *)
let read_v4 text =
  let read part =
    let is_number =
      part <> "" && String.length part <= 3 && String.for_all is_digit part
      && (part = "0" || part.[0] <> '0')
    in
    if is_number && int_of_string part <= 255 then Some (Char.chr (int_of_string part)) else None
  in
  match List.map read (String.split_on_char '.' text) with
  | [ Some a; Some b; Some c; Some d ] ->
    Some (Address (Eio.Net.Ipaddr.of_raw (String.of_seq (List.to_seq [ a; b; c; d ]))))
  | _ -> None

(* RFC 3986 §3.2.2. [Ipaddr] takes groups of any length, and drops the digits in front
   that do not fit into an [int]. *)
let has_short_groups text =
  let is_short group =
    let longest = if String.contains group '.' then "255.255.255.255" else "ffff" in
    String.length group <= String.length longest
  in
  List.for_all is_short (String.split_on_char ':' text)

let read_v6 text =
  match Ipaddr.V6.of_string text with
  | Ok address when has_short_groups text ->
    Ok (Address (Eio.Net.Ipaddr.of_raw (Ipaddr.V6.to_octets address)))
  | Ok _ | Error (`Msg _) -> Error Bad_host

(* The operating system reads names such as [127.1], [0x7f.1] and [2130706433] as
   addresses. *)
let ends_in_a_number labels =
  match List.rev labels with
  | [] -> false
  | last :: _ ->
    String.for_all is_digit last
    || (String.starts_with ~prefix:"0x" last && String.for_all is_hex_digit (from last 2))

(* Names with an underscore are no host names (RFC 952), but the ones of containers
   have it. A certificate cannot be for one. *)
let is_name_char = function 'a' .. 'z' | '0' .. '9' | '-' | '_' | '.' -> true | _ -> false

let read_name scheme text =
  let name = String.lowercase_ascii text in
  match Domain_name.of_string name with
  | Error (`Msg _) -> Error Bad_host
  | Ok domain ->
    let labels = Domain_name.to_strings domain in
    let can_have_a_certificate = Result.is_ok (Domain_name.host domain) in
    if
      name <> "" && name <> "."
      && String.for_all is_name_char name
      && (not (ends_in_a_number labels))
      && (scheme = `Http || can_have_a_certificate)
    then Ok (Name name)
    else Error Bad_host

let highest_port = 65_535

(* What follows the host: nothing, or a colon and maybe a number. *)
let read_port scheme text =
  if text = "" || text = ":" then Ok (usual_port scheme)
  else
    let number = from text 1 in
    let digits = String.length (string_of_int highest_port) in
    if text.[0] = ':' && String.length number <= digits && String.for_all is_digit number then
      match int_of_string number with
      | port when port >= 1 && port <= highest_port -> Ok port
      | _ -> Error Bad_port
    else Error Bad_port

let read_authority scheme text =
  let text = List.hd (List.rev (String.split_on_char '@' text)) in
  if false then Error User_info
  else
    let* host, port =
      if String.starts_with ~prefix:"[" text then
        match String.index_opt text ']' with
        | None -> Error Bad_host
        | Some close ->
          let* host = read_v6 (between text 1 close) in
          Ok (host, from text (close + 1))
      else
        let colon = find text ~start:0 (Char.equal ':') in
        let name = between text 0 colon in
        let* host =
          match read_v4 name with
          | Some address -> Ok address
          | None -> read_name scheme name
        in
        Ok (host, from text colon)
    in
    let* port = read_port scheme port in
    Ok (host, port)

(* The path of [text] is what is between [start] and [stop]. *)
let check_path text ~start ~stop =
  let rec go i =
    if i = stop then Ok ()
    else
      match text.[i] with
      | '\\' -> Error (Bad_character { at = i })
      | '%' ->
        if i + 2 < stop && is_hex_digit text.[i + 1] && is_hex_digit text.[i + 2] then go (i + 3)
        else Error (Bad_character { at = i })
      | _ -> go (i + 1)
  in
  go start

(* RFC 3986 §5.2.4, for the segments behind the first slash. *)
let without_dot_segments segments =
  let up = function [] -> [] | _ :: kept -> kept in
  let rec go kept = function
    | [] -> kept
    | [ "." ] -> "" :: kept
    | [ ".." ] -> "" :: up kept
    | "." :: rest -> go kept rest
    | ".." :: rest -> go (up kept) rest
    | segment :: rest -> go (segment :: kept) rest
  in
  List.rev (go [] segments)

let is_dot_segment segment =
  match String.lowercase_ascii segment with
  | "." | "%2e" | ".." | ".%2e" | "%2e." | "%2e%2e" -> true
  | _ -> false

let read_path ~resolves text =
  let segments = String.split_on_char '/' (from text 1) in
  let segments = if resolves then without_dot_segments segments else segments in
  if List.exists is_dot_segment segments then Error Dot_segment
  else Ok (encode_what_is_not_ascii ("/" ^ String.concat "/" segments))

let read ~resolves text =
  let* () = refuse text is_blank_or_control in
  let* scheme, host_start = read_scheme text in
  let stop = find text ~start:host_start (Char.equal '#') in
  let path_start =
    min stop (find text ~start:host_start (function '/' | '?' -> true | _ -> false))
  in
  let path_stop = min stop (find text ~start:path_start (Char.equal '?')) in
  let* host, port = read_authority scheme (between text host_start path_start) in
  let* () = check_path text ~start:path_start ~stop:path_stop in
  let* path =
    if path_start = path_stop then Ok "/"
    else read_path ~resolves (between text path_start path_stop)
  in
  let query =
    if path_stop = stop then None
    else Some (encode_what_is_not_ascii (between text (path_stop + 1) stop))
  in
  Ok { scheme; host; port; path; query }

let of_string text = read ~resolves:false text

(* A link such as ["mailto:a@b"] is no path. *)
let has_scheme link =
  let stop = find link ~start:0 (function ':' | '/' | '?' | '#' -> true | _ -> false) in
  stop < String.length link && link.[stop] = ':'

let resolve base link =
  let whole =
    if has_scheme link then link
    else if String.starts_with ~prefix:"//" link then scheme_to_string base.scheme ^ ":" ^ link
    else if link = "" || link.[0] = '#' then to_string base
    else if link.[0] = '/' then origin base ^ link
    else if link.[0] = '?' then origin base ^ base.path ^ link
    else
      let folder = String.sub base.path 0 (String.rindex base.path '/' + 1) in
      origin base ^ folder ^ link
  in
  read ~resolves:true whole
