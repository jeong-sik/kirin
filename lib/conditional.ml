let etag_field = "etag"
let last_modified_field = "last-modified"

let without names headers = List.fold_left Http.Header.remove headers names

(* [fields] in place of the ones with the same names. *)
let override headers fields =
  Http.Header.add_list (without (List.map fst fields) headers) fields

(* A 304 has these fields when the 200 has them (RFC 9110, 15.4.5): a cache takes them over,
   and with Vary it decides for whom its copy is. The policy of a page belongs to them, because
   [Security_headers] puts its own one where there is none. With each one, whether the log has
   said that one is missing. It is the same mistake for each request. *)
let of_every_304 =
  List.map
    (fun name -> name, Atomic.make false)
    [
      "Cache-Control"; "Content-Location"; "Content-Security-Policy"; "Expires"; "Vary";
      "X-Frame-Options";
    ]

let warn req (name, said) =
  if not (Atomic.exchange said true) then
    Logger.warn
      "%s: this page has %s, but ~headers of Conditional.respond has not. A 304 would lack it, so \
       the page goes out without its tag, and is made again for each request."
      (Request.path req) name

let respond ?etag ?last_modified ?(headers = []) (req : Request.t) build =
  let fields =
    let version =
      Option.to_list (Option.map (fun tag -> etag_field, Etag.to_string tag) etag)
      @ Option.to_list
          (Option.map (fun time -> last_modified_field, Kirin_http.Date.to_string time) last_modified)
    in
    Response.headers (Response.make ~headers:(headers @ version) (`String ""))
  in
  match Precondition.check ?etag ?last_modified req.meth req.headers with
  | Not_modified -> Representation.not_modified fields
  | Failed -> Representation.failed (Http.Header.init ())
  | Go_on -> (
      let response : Response.t = build () in
      match req.meth, response.status with
      | (`GET | `HEAD), `OK ->
        let headers = override response.headers (Http.Header.to_list fields) in
        let content = Representation.content_of_body response.body in
        let not_in_304 (name, _) =
          Http.Header.mem headers name && not (Http.Header.mem fields name)
        in
        let missing = List.filter not_in_304 of_every_304 in
        if missing = [] || (etag = None && last_modified = None) then
          Representation.send req { etag; last_modified; headers; content }
        else begin
          List.iter (warn req) missing;
          let headers = without [ etag_field; last_modified_field ] headers in
          Representation.send req { etag = None; last_modified = None; headers; content }
        end
      | _, _ -> response)

let with_tag (response : Response.t) =
  match response.body with
  | String text when text <> "" && not (Http.Header.mem response.headers etag_field) ->
    Etag.set (Etag.generate text) response
  | String _ | Stream _ | Upgrade _ | Problem _ -> response

let middleware handler (req : Request.t) =
  let response : Response.t = handler req in
  match req.meth, response.status with
  | (`GET | `HEAD), `OK -> (
      let response = with_tag response in
      let version field read = Option.bind (Response.header field response) read in
      match
        version etag_field Etag.parse, version last_modified_field Kirin_http.Date.parse
      with
      | None, None -> response
      | etag, last_modified ->
        Representation.answer req
          {
            etag;
            last_modified;
            headers = response.headers;
            content = Representation.content_of_body response.body;
          })
  | _, _ -> response
