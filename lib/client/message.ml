module Field = Kirin_http.Field

type content = { content_type : string; bytes : string }

type t = {
  meth : Http.Method.t;
  url : Url.t;
  headers : (string * string) list;
  content : content option;
  from_another_site : bool;
  for_a_page : bool;
}

let content_type = "Content-Type"
let cookie = "Cookie"
let user_agent = "User-Agent"
let default_user_agent = "kirin"

let has name headers =
  let name = String.lowercase_ascii name in
  List.exists (fun (other, _) -> String.lowercase_ascii other = name) headers

(* They say where the request ends, where it goes, and what becomes of the connection.
   The server and the client have to agree on that. *)
let written_by_the_client = [ "connection"; "content-length"; "host"; "transfer-encoding" ]

let is_allowed ((name, _) as field) =
  Field.is_valid field && not (List.mem (String.lowercase_ascii name) written_by_the_client)

(* [`Other "HEAD"] would go out as a HEAD, and its response would be read as one with a
   body. *)
let is_method (meth : Http.Method.t) =
  match meth with
  | `CONNECT -> false
  | `Other name -> Field.is_token name && Http.Method.of_string name = meth
  | `GET | `HEAD | `POST | `PUT | `PATCH | `DELETE | `OPTIONS | `TRACE -> true

(* What a browser writes about a request: that a page of another site has caused it, and
   whether it is for something else than a whole page. *)

let says_cross_site (name, value) =
  String.lowercase_ascii name = "sec-fetch-site" && value = "cross-site"

let says_no_page (name, value) =
  match String.lowercase_ascii name with
  | "sec-fetch-mode" -> value <> "navigate"
  | "sec-fetch-dest" -> value <> "document"
  | _ -> false

let make meth url ~headers content =
  let fields_of_content =
    match content with
    | Some { content_type = value; bytes = _ } when not (has content_type headers) ->
      [ content_type, value ]
    | Some _ | None -> []
  in
  let own = if has user_agent headers then [] else [ user_agent, default_user_agent ] in
  match List.find_opt (fun field -> not (is_allowed field)) (headers @ fields_of_content) with
  | Some (name, _) -> Error (Error.Bad_header name)
  | None when not (is_method meth) -> Error Error.Bad_method
  | None ->
    Ok
      {
        meth;
        url;
        headers = headers @ fields_of_content @ own;
        content;
        from_another_site = List.exists says_cross_site headers;
        for_a_page = not (List.exists says_no_page headers);
      }

let from t : Cookies.from =
  match t.meth with
  | _ when not t.from_another_site -> Same_site
  | (`GET | `HEAD | `OPTIONS | `TRACE) when t.for_a_page -> Link
  | `GET | `HEAD | `OPTIONS | `TRACE | `POST | `PUT | `PATCH | `DELETE | `CONNECT | `Other _ ->
    Cross_site

let with_cookies cookies t =
  if cookies = [] || has cookie t.headers then t
  else
    let pairs = List.map (fun (name, value) -> name ^ "=" ^ value) cookies in
    { t with headers = t.headers @ [ cookie, String.concat "; " pairs ] }

let describes_the_content name = String.starts_with ~prefix:"content-" name

let for_every_server name =
  List.mem name [ "accept"; "accept-encoding"; "accept-language"; "user-agent" ]

(* [wanted] gets the names in lower case. *)
let filter wanted = List.filter (fun (name, _) -> wanted (String.lowercase_ascii name))

let as_get t =
  let headers = filter (fun name -> not (describes_the_content name)) t.headers in
  { t with meth = `GET; headers; content = None }

let moved t url = { t with url }

let moved_away t url =
  let from_another_site = t.from_another_site || not (Cookies.same_site t.url url) in
  { t with url; headers = filter for_every_server t.headers; from_another_site }

(* A server may wait for the length of a POST without a body. For the other methods
   without a body the field would say nothing (RFC 9110 §8.6). *)
let length t =
  match t.content, t.meth with
  | Some { bytes; content_type = _ }, _ -> Some (String.length bytes)
  | None, (`POST | `PUT | `PATCH) -> Some 0
  | None, (`GET | `HEAD | `DELETE | `OPTIONS | `TRACE | `CONNECT | `Other _) -> None

let head t =
  let head = Buffer.create 512 in
  let field (name, value) = Printf.bprintf head "%s: %s\r\n" name value in
  Printf.bprintf head "%s %s HTTP/1.1\r\n" (Http.Method.to_string t.meth) (Url.target t.url);
  field ("Host", Url.authority t.url);
  List.iter field t.headers;
  Option.iter (fun length -> field ("Content-Length", string_of_int length)) (length t);
  Buffer.add_string head "\r\n";
  Buffer.contents head

let to_strings t =
  match t.content with
  | Some { bytes; content_type = _ } -> [ head t; bytes ]
  | None -> [ head t ]

let is_idempotent t =
  match t.meth with
  | `GET | `HEAD | `OPTIONS | `TRACE | `PUT | `DELETE -> true
  | `POST | `PATCH | `CONNECT | `Other _ -> false
