let cache_control = "cache-control"

let always resp =
  let headers = Http.Header.remove (Kirin.Response.headers resp) cache_control in
  Kirin.Response.with_header cache_control "private, no-store"
    { resp with Kirin.Response.headers }

(* A shared cache may store a response with "no-cache", but asks the server each
   time before it uses it. *)
let unless_stated resp =
  let directives = Kirin_http.Field.members (Kirin.Response.headers resp) cache_control in
  let is_stated = List.exists (fun name -> List.mem name directives) in
  if is_stated [ "private"; "no-store"; "no-cache" ] then resp else always resp

let unless_set resp =
  if Option.is_some (Kirin.Response.header cache_control resp) then resp else always resp

let vary names resp =
  let present = Kirin_http.Field.members (Kirin.Response.headers resp) "vary" in
  match
    List.filter (fun name -> not (List.mem (String.lowercase_ascii name) present)) names
  with
  | [] -> resp
  | missing -> Kirin.Response.with_header "vary" (String.concat ", " missing) resp
