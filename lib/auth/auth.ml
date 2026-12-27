module Request = Kirin.Request
module Response = Kirin.Response
module Api = Kirin.Api
module Field = Kirin_http.Field

type refusal =
  | Unknown
  | Forbidden
  | Answer of Response.t

type 'p check = {
  reads : string list;  (* names of request headers *)
  challenges : Request.t -> string list;  (* for the WWW-Authenticate of a 401 *)
  credentials : Api.credentials list option;  (* [None] when nobody has said what they are *)
  run : Request.t -> ('p, refusal) result;
}

(* A challenge as RFC 9110 section 11.3 writes it, with every value in quotes. *)
let challenge ~fn (scheme, parameters) =
  let quote value =
    String.to_seq value
    |> Seq.flat_map (function
         | ('"' | '\\') as c -> List.to_seq [ '\\'; c ]
         | c -> Seq.return c)
    |> String.of_seq
    |> Printf.sprintf "\"%s\""
  in
  let text =
    match parameters with
    | [] -> scheme
    | _ :: _ ->
      List.map (fun (name, value) -> name ^ "=" ^ quote value) parameters
      |> String.concat ", "
      |> Printf.sprintf "%s %s" scheme
  in
  if List.for_all Field.is_token (scheme :: List.map fst parameters)
     && Field.is_valid ("www-authenticate", text)
  then text
  else invalid_arg (Printf.sprintf "Auth.%s: %S cannot stand in WWW-Authenticate" fn text)

let check_name ~fn name =
  if not (Field.is_token name) then
    invalid_arg (Printf.sprintf "Auth.%s: %S is not the name of a header" fn name)

(* {1 Checks} *)

let make ?credentials ~reads ~challenge:how run =
  List.iter (check_name ~fn:"make") reads;
  let challenge = challenge ~fn:"make" how in
  let credentials =
    match credentials, List.map String.lowercase_ascii reads with
    | None, [ "authorization" ] -> Some [ Api.Authorization (fst how) ]
    | (Some _ | None), _ -> credentials
  in
  { reads; challenges = (fun _ -> [ challenge ]); credentials; run }

(* RFC 6750 section 2.1. The name of a scheme ignores case (RFC 9110 section 11.1). *)
let bearer_token req =
  match Http.Header.get_multi (Request.headers req) "authorization" with
  | [ credentials ] -> (
    match String.index_opt credentials ' ' with
    | Some i when String.lowercase_ascii (String.sub credentials 0 i) = "bearer" ->
      Some (String.trim (String.sub credentials i (String.length credentials - i)))
    | Some _ | None -> None)
  | [] | _ :: _ -> None

let bearer ?(parameters = [ ("realm", "api") ]) verify =
  (* RFC 6750 section 3. *)
  if parameters = [] then invalid_arg "Auth.bearer: the challenge needs a parameter";
  let challenge parameters = challenge ~fn:"bearer" ("Bearer", parameters) in
  let without_token = challenge parameters
  and with_token = challenge (parameters @ [ ("error", "invalid_token") ]) in
  {
    reads = [ "Authorization" ];
    challenges =
      (fun req -> [ (if Option.is_some (bearer_token req) then with_token else without_token) ]);
    credentials = Some [ Api.Authorization "Bearer" ];
    run = (fun req -> Option.fold (bearer_token req) ~none:(Error Unknown) ~some:verify);
  }

let api_key ?(header = "X-API-Key") verify =
  make ~credentials:[ Api.Header header ] ~reads:[ header ]
    ~challenge:("ApiKey", [ ("header", header) ])
    (fun req -> Option.fold (Request.header header req) ~none:(Error Unknown) ~some:verify)

(* {1 Combining them} *)

let and_then f check = { check with run = (fun req -> Result.bind (check.run req) f) }
let only may = and_then (fun principal -> if may principal then Ok principal else Error Forbidden)

let first checks =
  if List.is_empty checks then invalid_arg "Auth.first: no checks";
  let rec attempt refusal req = function
    | [] -> Error refusal
    | check :: rest -> (
      match check.run req, refusal with
      | Ok principal, _ -> Ok principal
      | Error another, Unknown -> attempt another req rest
      | Error _, (Forbidden | Answer _) -> attempt refusal req rest)
  in
  let with_those_of check others =
    match check.credentials, others with
    | Some credentials, Some others -> Some (credentials @ others)
    | None, _ | _, None -> None
  in
  {
    reads = List.concat_map (fun check -> check.reads) checks |> List.sort_uniq String.compare;
    challenges = (fun req -> List.concat_map (fun check -> check.challenges req) checks);
    credentials = List.fold_right with_those_of checks (Some []);
    run = (fun req -> attempt Unknown req checks);
  }

(* {1 Rules for routes} *)

(* A browser that opens a page, and not a script on a page that asks for data.
   Browsers from before 2023 do not say so, nor do those on a site without HTTPS,
   but they ask for HTML. *)
let opens_a_page req =
  match Request.header "sec-fetch-mode" req with
  | Some mode -> String.equal mode "navigate"
  | None ->
    Field.members (Request.headers req) "accept"
    |> List.exists (fun range ->
         match String.split_on_char ';' range with
         | media_type :: _ -> String.equal (String.trim media_type) "text/html"
         | [] -> false)

(* What a form sent cannot be sent again after the login. *)
let login_address login req =
  match Request.meth req with
  | `GET | `HEAD ->
    let { Kirin_http.Target.path; query; segments = _ } = Request.target req in
    let wanted = path ^ Option.fold query ~none:"" ~some:(fun query -> "?" ^ query) in
    let separator = if String.contains login '?' then "&" else "?" in
    String.concat separator [ login; Kirin.Urlencoded.encode [ ("next", wanted) ] ]
  | _ -> login

let refuse ?login check req = function
  | Answer resp -> resp
  | Forbidden -> Response.problem `Forbidden ~detail:"You may not do this."
  | Unknown -> (
    match login with
    | Some login when opens_a_page req ->
      Response.redirect ~status:`See_other (login_address login req)
    | Some _ | None ->
      List.fold_left
        (fun resp challenge -> Response.add_header "www-authenticate" challenge resp)
        (Response.problem `Unauthorized ~detail:"You have to log in first.")
        (check.challenges req))

(* What the application says about an exception of [handler] is for this one client
   too. *)
let keep_from_others check change =
  Kirin.on_response (fun _req resp -> change resp |> Not_shared.vary check.reads)

let require ?login check handler =
  if not (Option.fold login ~none:true ~some:Response.is_local) then
    invalid_arg "Auth.require: login has to be a path of this site";
  keep_from_others check Not_shared.unless_stated (fun req ->
    match check.run req with
    | Ok principal -> handler principal req
    | Error refusal -> refuse ?login check req refusal)

let input check =
  match check.credentials with
  | Some credentials -> Api.custom ~credentials (require check)
  | None ->
    invalid_arg "Auth.input: a document cannot say what this check reads. Auth.make takes ~credentials"

let optional check handler req =
  let change, handler =
    match check.run req with
    | Ok principal -> (Not_shared.unless_stated, handler (Some principal))
    | Error (Answer resp) -> (Not_shared.unless_stated, fun _req -> resp)
    | Error (Unknown | Forbidden) -> (Not_shared.unless_set, handler None)
  in
  keep_from_others check change handler req

let everyone handler = handler
let run check req = check.run req
