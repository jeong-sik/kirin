module Date = Kirin_http.Date

type cookie = {
  name : string;
  value : string;
  domain : string;
  host_only : bool;  (* it is not for the hosts below [domain] *)
  path : string;
  secure : bool;
  ends : float;  (* [infinity]: it lives as long as the jar *)
}

(* The oldest one first. *)
type t = cookie list Atomic.t

let create () = Atomic.make []

let rec update t fn =
  let before = Atomic.get t in
  if not (Atomic.compare_and_set t before (fn before)) then update t fn

(* Which requests a cookie is for *)

let ip (address : Eio.Net.Ipaddr.v4v6) = Ipaddr.of_octets_exn (address :> string)

let host (url : Url.t) =
  match url.host with
  | Name name -> name
  | Address address -> Ipaddr.to_string (ip address)

let is_below name ~domain = String.ends_with ~suffix:("." ^ domain) name

(* There is no domain above an address. *)
let is_in_domain (url : Url.t) domain =
  host url = domain
  ||
  match url.host with
  | Name name -> is_below name ~domain
  | Address _ -> false

let path_matches path ~cookie_path =
  path = cookie_path
  || String.starts_with ~prefix:cookie_path path
     && (String.ends_with ~suffix:"/" cookie_path || path.[String.length cookie_path] = '/')

let is_loopback address =
  match ip address with
  | V4 address -> Ipaddr.V4.(Prefix.mem address Prefix.loopback)
  | V6 address -> Ipaddr.V6.compare address Ipaddr.V6.localhost = 0

(* Nobody is in between when the server is on the same machine, so browsers want no TLS
   there. *)
let is_protected (url : Url.t) =
  match url.scheme, url.host with
  | `Https, (Name _ | Address _) -> true
  | `Http, Name name -> name = "localhost" || is_below name ~domain:"localhost"
  | `Http, Address address -> is_loopback address

let is_for url ~now cookie =
  now < cookie.ends
  && (if cookie.host_only then host url = cookie.domain else is_in_domain url cookie.domain)
  && path_matches url.path ~cookie_path:cookie.path
  && (is_protected url || not cookie.secure)

let find t ~now url =
  let longer_path_first a b = Int.compare (String.length b.path) (String.length a.path) in
  List.filter (is_for url ~now) (Atomic.get t)
  |> List.stable_sort longer_path_first
  |> List.map (fun cookie -> cookie.name, cookie.value)

(* What a Set-Cookie field says *)

(* ["a = b"] is "a" and "b", and ["a"] is "a" and "". *)
let cut text =
  match String.index_opt text '=' with
  | None -> String.trim text, ""
  | Some at ->
    let after = at + 1 in
    ( String.trim (String.sub text 0 at),
      String.trim (String.sub text after (String.length text - after)) )

let longest_attribute = 1024

(* With the last one first: of two with the same name the later one counts. *)
let read_attributes parts =
  List.rev_map cut parts
  |> List.filter_map (fun (name, value) ->
       if String.length value > longest_attribute then None
       else Some (String.lowercase_ascii name, value))

let is_digits text = text <> "" && String.for_all (function '0' .. '9' -> true | _ -> false) text

(* It may have more digits than an [int]. *)
let seconds text =
  let digits =
    if String.starts_with ~prefix:"-" text then String.sub text 1 (String.length text - 1)
    else text
  in
  if is_digits digits then Some (float_of_string text) else None

(* Many servers write "Wed, 21-Oct-2026 07:28:00 GMT", which is none of the formats of
   HTTP. *)
let date text =
  match Date.parse text with
  | Some _ as time -> time
  | None -> Date.parse (String.map (function '-' -> ' ' | other -> other) text)

let longest_life = 400. *. 86_400.

let end_of attributes ~now =
  let first wanted read =
    List.find_map (fun (name, value) -> if name = wanted then read value else None) attributes
  in
  match first "max-age" seconds, first "expires" date with
  | Some seconds, _ -> now +. Float.min seconds longest_life
  | None, Some time -> Float.min time (now +. longest_life)
  | None, None -> infinity

(* The domain, and whether the hosts below it are left out. [None] when the server may
   not speak for it. *)
let domain_of url attributes =
  let own = host url in
  let asked_for =
    match List.assoc_opt "domain" attributes with
    | None -> ""
    | Some domain when String.starts_with ~prefix:"." domain ->
      String.lowercase_ascii (String.sub domain 1 (String.length domain - 1))
    | Some domain -> String.lowercase_ascii domain
  in
  if asked_for = "" then Some (own, true)
  else if not (is_in_domain url asked_for) then None
  else if String.contains asked_for '.' then Some (asked_for, false)
  (* Everybody can have a name below "com". *)
  else if asked_for = own then Some (own, true)
  else None

let directory path =
  match String.rindex_opt path '/' with
  | None | Some 0 -> "/"
  | Some last -> String.sub path 0 last

let path_of (url : Url.t) attributes =
  match List.assoc_opt "path" attributes with
  | Some path when String.starts_with ~prefix:"/" path -> path
  | Some _ | None -> directory url.path

let longest = 4096

(* [None] for one that a browser does not take. *)
let read url ~now text =
  match String.split_on_char ';' text with
  | [] -> None
  | pair :: attributes ->
    let name, value = cut pair and attributes = read_attributes attributes in
    let secure = List.mem_assoc "secure" attributes in
    let for_other_sites =
      Option.map String.lowercase_ascii (List.assoc_opt "samesite" attributes) = Some "none"
    in
    let promises prefix = String.starts_with ~prefix (String.lowercase_ascii name) in
    let take (domain, host_only) =
      let is_for_the_host = host_only && List.assoc_opt "path" attributes = Some "/" in
      let is_refused =
        name = ""
        || (not (String.contains pair '='))
        || String.length name + String.length value > longest
        || (secure && not (is_protected url))
        || (for_other_sites && not secure)
        || (promises "__secure-" && not secure)
        || (promises "__host-" && not (secure && is_for_the_host))
      in
      if is_refused then None
      else
        let path = path_of url attributes and ends = end_of attributes ~now in
        Some { name; value; domain; host_only; path; secure; ends }
    in
    Option.bind (domain_of url attributes) take

(* The jar *)

let is_same a b =
  a.name = b.name && a.domain = b.domain && a.host_only = b.host_only && a.path = b.path

(* Somebody between the client and a server without TLS can set any cookie. It must not
   come in front of one that TLS has protected. *)
let would_hide url cookie other =
  other.secure
  && (not cookie.secure)
  && (not (is_protected url))
  && cookie.name = other.name
  && (cookie.domain = other.domain
     || is_below cookie.domain ~domain:other.domain
     || is_below other.domain ~domain:cookie.domain)
  && path_matches cookie.path ~cookie_path:other.path

(* A new value takes the place of the old one, and is as old as that. *)
let put cookie cookies =
  if List.exists (is_same cookie) cookies then
    List.map (fun other -> if is_same cookie other then cookie else other) cookies
  else cookies @ [ cookie ]

let rec without_first is_one = function
  | [] -> []
  | cookie :: others when is_one cookie -> others
  | cookie :: others -> cookie :: without_first is_one others

(* One cookie comes at a time, so there is at most one too many. The oldest one goes, but
   none with [Secure] as long as there are others: anybody between the client and a server
   without TLS can set as many of those as there is room for. *)
let at_most count is_one cookies =
  if List.length (List.filter is_one cookies) <= count then cookies
  else
    let is_open cookie = is_one cookie && not cookie.secure in
    without_first (if List.exists is_open cookies then is_open else is_one) cookies

let most_of_a_domain = 50
let most = 3000

let receive t ~now url headers =
  let take cookies text =
    match read url ~now text with
    | None -> cookies
    | Some cookie when List.exists (would_hide url cookie) cookies -> cookies
    | Some cookie ->
      put cookie cookies
      (* A server deletes a cookie by setting one that has ended. None that has ended may
         take the place of another one. *)
      |> List.filter (fun other -> now < other.ends)
      |> at_most most_of_a_domain (fun other -> other.domain = cookie.domain)
      |> at_most most (fun _ -> true)
  in
  match Http.Header.get_multi headers "set-cookie" with
  | [] -> ()
  | fields -> update t (fun cookies -> List.fold_left take cookies fields)
