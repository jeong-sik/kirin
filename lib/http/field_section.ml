type request = {
  meth : string;
  path : string option;
  headers : Http.Header.t;
}

let ( let* ) = Result.bind
let error reason = Printf.ksprintf Result.error reason

let is_blank = function ' ' | '\t' -> true | _ -> false
let is_capital = function 'A' .. 'Z' -> true | _ -> false

(* RFC 9113 §8.2.1 *)
let check_value (name, value) =
  let length = String.length value in
  if not (String.for_all Field.is_value_char value) then
    error "%s has a character that no value may have" name
  else if length > 0 && (is_blank value.[0] || is_blank value.[length - 1]) then
    error "the value of %s begins or ends with a blank" name
  else Ok ()

let is_about_the_connection = function
  | "connection" | "keep-alive" | "proxy-connection" | "transfer-encoding" | "upgrade" -> true
  | _ -> false

let check_field ((name, value) as field) =
  if not (Field.is_token name) then error "%S is not the name of a field, or not here" name
  else if String.exists is_capital name then error "%s has capital letters" name
  else if is_about_the_connection name then error "HTTP/2 has no %s" name
  else if name = "te" && value <> "trailers" then error "te is %S" value
  else check_value field

let rec check_fields = function
  | [] -> Ok ()
  | field :: fields ->
    let* () = check_field field in
    check_fields fields

let trailers = check_fields

let meth = ":method"
let scheme = ":scheme"
let path = ":path"
let authority = ":authority"
let is_of_a_request name = List.mem name [ meth; scheme; path; authority ]

(* The fields in front whose names begin with a colon, and the others. *)
let rec split pseudo = function
  | ((name, _) as field) :: fields when String.starts_with ~prefix:":" name ->
    if not (is_of_a_request name) then error "a request has no %s" name
    else if List.mem_assoc name pseudo then error "%s comes twice" name
    else
      let* () = check_value field in
      split (field :: pseudo) fields
  | regular -> Ok (pseudo, regular)

(* What the target is made of. Whatever the scheme says, it is the connection that
   shows whether there is TLS. *)
let target ~meth:name pseudo =
  match name, List.assoc_opt scheme pseudo, List.assoc_opt path pseudo with
  | "CONNECT", None, None -> Ok None
  | "CONNECT", _, _ -> error "CONNECT with a scheme or a path"
  | _, None, _ -> error "a request without %s" scheme
  | _, _, None -> error "a request without %s" path
  | _, Some _, Some "" -> error "%s is empty" path
  | _, Some _, (Some _ as path) -> Ok path

let host = "host"
let cookie = "cookie"

let with_host pseudo fields =
  match List.assoc_opt authority pseudo with
  | None -> Ok fields
  | Some authority ->
    let hosts, others = List.partition (fun (name, _) -> name = host) fields in
    let is_the_same (_, value) =
      String.lowercase_ascii value = String.lowercase_ascii authority
    in
    if List.for_all is_the_same hosts then Ok ((host, authority) :: others)
    else error "Host is not the same as the authority"

let with_one_cookie fields =
  match List.partition (fun (name, _) -> name = cookie) fields with
  | ([] | [ _ ]), _ -> fields
  | cookies, others -> (cookie, String.concat "; " (List.map snd cookies)) :: others

let request fields =
  let* pseudo, regular = split [] fields in
  let* () = check_fields regular in
  match List.assoc_opt meth pseudo with
  | None -> error "a request without %s" meth
  | Some meth when not (Field.is_token meth) -> error "%S is not a method" meth
  | Some meth ->
    let* path = target ~meth pseudo in
    let* fields = with_host pseudo regular in
    Ok { meth; path; headers = Http.Header.of_list (with_one_cookie fields) }

let response status fields =
  let field (name, value) =
    let name = String.lowercase_ascii name in
    if is_about_the_connection name then None else Some (name, String.trim value)
  in
  (":status", string_of_int (Http.Status.to_int status)) :: List.filter_map field fields
