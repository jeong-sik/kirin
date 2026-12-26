(* The value of the field, and the one that takes its place when the response is
   for one user. *)
type t = { text : string; for_one_user : string }

let field = "cache-control"
let same text = { text; for_one_user = text }
let no_store = same "no-store"
let private_no_cache = same "private, no-cache"
let no_cache = { private_no_cache with text = "no-cache" }

let immutable =
  let for_a_year = "max-age=31536000, immutable" in
  { text = "public, " ^ for_a_year; for_one_user = "private, " ^ for_a_year }

let time name seconds =
  if seconds < 0 then
    invalid_arg (Printf.sprintf "Cache_control: %s cannot be %d seconds" name seconds);
  Printf.sprintf ", %s=%d" name seconds

let private_ ?stale_while_revalidate seconds =
  same
    ("private" ^ time "max-age" seconds
    ^ Option.fold stale_while_revalidate ~none:"" ~some:(time "stale-while-revalidate"))

let public ?s_maxage ?stale_while_revalidate seconds =
  {
    text =
      "public" ^ time "max-age" seconds
      ^ Option.fold s_maxage ~none:"" ~some:(time "s-maxage")
      ^ Option.fold stale_while_revalidate ~none:"" ~some:(time "stale-while-revalidate");
    for_one_user = (private_ ?stale_while_revalidate seconds).text;
  }

let for_one_user policy = same policy.for_one_user
let to_string t = t.text

let set policy (response : Response.t) =
  { response with headers = Http.Header.replace response.headers field policy.text }

let middleware policy =
  Middleware.on_response @@ fun (req : Request.t) (response : Response.t) ->
  let has name = Http.Header.mem response.headers name in
  match req.meth with
  | `POST | `PUT | `PATCH | `DELETE | `OPTIONS | `TRACE | `CONNECT | `Other _ -> response
  | `GET | `HEAD ->
    let code = Http.Status.to_int response.status in
    if has field then response
    else if code >= 400 then set no_store response
    else if (code >= 200 && code < 300) || response.status = `Not_modified then
      set (if has "set-cookie" then for_one_user policy else policy) response
    else response
