(* -- gzip --------------------------------------------------------------- *)

let step = De.io_buffer_size (* 64 KiB *)
let window_bits = 15 (* the largest window that the format has: 32 KiB *)
let level = 6 (* what the gzip program uses *)

(* Room for this many literals and copies between the two halves of the
   encoder. *)
let queue_size = 4096

(* No time of modification: the same text has to give the same bytes. *)
let configuration = Gz.Higher.configuration Gz.Unix (fun () -> 0l)

(* The text that the encoder can still copy from. The memory has what was in it
   before. *)
let window () = De.Lz77.make_window ~bits:window_bits

let zeroes =
  let size = 2 lsl window_bits (* of a window *) in
  Bigstringaf.of_string ~off:0 ~len:size (String.make size '\000')

(* The encoder looks behind the end of the text too. When two copies are equally good,
   what it finds there can decide which one it takes. A window cannot be written from
   outside, but an encoder of level 0 fills it with its input before all else. *)
let clean_window () =
  let window = window () in
  let encoder = De.Lz77.state ~level:0 ~q:(De.Queue.create 2) ~w:window `Manual in
  De.Lz77.src encoder zeroes 0 (Bigstringaf.length zeroes);
  ignore (De.Lz77.compress encoder : De.Lz77.decode);
  window

let gzip_in_steps ~window ~between text =
  let compressed = Buffer.create ((String.length text / 2) + 64) in
  let taken = ref 0 in
  let refill input =
    let length = min step (String.length text - !taken) in
    if !taken > 0 && length > 0 then between ();
    Bigstringaf.blit_from_string text ~src_off:!taken input ~dst_off:0 ~len:length;
    taken := !taken + length;
    length
  in
  let flush output length =
    Buffer.add_string compressed (Bigstringaf.substring output ~off:0 ~len:length)
  in
  Gz.Higher.compress ~level ~w:window ~q:(De.Queue.create queue_size) ~refill ~flush ()
    configuration (De.bigstring_create step) (De.bigstring_create step);
  Buffer.contents compressed

let gzip text = gzip_in_steps ~window:(clean_window ()) ~between:ignore text

(* Without a clean window, which would cost every response something: nobody gets a part
   of these bytes, so it does no harm when they are others the next time. *)
let gzip_for_response ?pool text =
  if String.length text <= step then gzip_in_steps ~window:(window ()) ~between:ignore text
  else
    let run () =
      gzip_in_steps ~window:(window ()) ~between:With_or_without_eio.yield text
    in
    match pool with
    | None -> run ()
    | Some pool -> Eio.Executor_pool.submit_exn pool ~weight:1.0 run

(* -- What the client takes ------------------------------------------------ *)

let accepts (req : Request.t) =
  let codings =
    List.concat_map Weighted_list.parse (Http.Header.get_multi req.headers "accept-encoding")
  in
  let weight names =
    List.find_map
      (fun (name, weight) ->
        if List.mem (String.lowercase_ascii name) names then Some weight else None)
      codings
  in
  (* RFC 9110, 8.4.1.3: x-gzip is gzip. *)
  let gzip =
    match weight [ "gzip"; "x-gzip" ] with Some weight -> Some weight | None -> weight [ "*" ]
  in
  match gzip, weight [ "identity" ] with
  | (None | Some 0), _ -> false
  | Some _, None -> true
  | Some gzip, Some as_it_is -> gzip >= as_it_is

(* -- Tags ------------------------------------------------------------------ *)

let suffix = "-gzip"

(* Also of a weak tag. A cache that has the compressed form only, and asks for a
   client without gzip, must not hear that this form is good. *)
let compressed_tag = Etag.map (fun text -> text ^ suffix)

let original_tag (Etag.Strong text | Etag.Weak text as tag) =
  let length = String.length text - String.length suffix in
  if String.ends_with ~suffix text then
    Some (Etag.map (fun text -> String.sub text 0 length) tag)
  else None

let tags (req : Request.t) name =
  List.concat_map Etag.parse_list (Http.Header.get_multi req.headers name)

(* The tags of compressed bodies in the field [name], also as the handler knows
   them. *)
let with_original_tags name (req : Request.t) =
  match List.filter_map original_tag (tags req name) with
  | [] -> req
  | originals ->
    let line = String.concat ", " (List.map Etag.to_string originals) in
    Request.with_headers (Http.Header.add req.headers name line) req

let etag_of response = Option.bind (Response.header "etag" response) Etag.parse

(* A 304 names the version that the client has, so that a cache with several
   knows which one is meant (RFC 9111, 4.3.4). *)
let name_what_the_client_has req response =
  match etag_of response with
  | None -> response
  | Some tag ->
    let has tag = List.exists (Etag.equal_weak tag) (tags req "if-none-match") in
    if has (compressed_tag tag) && not (has tag) then Etag.set (compressed_tag tag) response
    else response

(* -- The middleware ---------------------------------------------------------- *)

let vary = "vary"

let vary_by_encoding (response : Response.t) =
  let named = Kirin_http.Field.members response.headers vary in
  if List.mem "accept-encoding" named || List.mem "*" named then response
  else
    let add fields = [ String.concat ", " (fields @ [ "Accept-Encoding" ]) ] in
    { response with headers = Http.Header.update_all response.headers vary add }

let may_be_compressed types (response : Response.t) =
  (not (Http.Header.mem response.headers "content-encoding"))
  && (not (List.mem "no-transform" (Kirin_http.Field.members response.headers "cache-control")))
  && Option.fold (Response.header "content-type" response) ~none:false
       ~some:(Media_type.compresses types)

(* What the handler has said about the other bytes, with the digests of RFC 9530. There
   are no parts of these ones, because they are not kept. *)
let about_other_bytes = [ "content-length"; "accept-ranges"; "content-digest"; "repr-digest" ]

let with_compressed_body body (response : Response.t) : Response.t =
  let headers = List.fold_left Http.Header.remove response.headers about_other_bytes in
  let headers = Http.Header.replace headers "content-encoding" "gzip" in
  let response = { response with headers; body = String body } in
  Option.fold (etag_of response) ~none:response ~some:(fun tag ->
    Etag.set (compressed_tag tag) response)

let default_min_size = 1024

let middleware ?(min_size = default_min_size) ?(types = Media_type.default) ?pool handler
    (req : Request.t) =
  let accepted = accepts req in
  let asked = with_original_tags "if-match" req in
  (* A client that does not take gzip now must not hear that its compressed copy
     is still good. For [If-Match] it only counts which version it is. *)
  let asked = if accepted then with_original_tags "if-none-match" asked else asked in
  let response : Response.t = handler asked in
  match response.status, response.body with
  | `Not_modified, _ ->
    let response = vary_by_encoding response in
    if accepted then name_what_the_client_has req response else response
  | `No_content, _ | `Conflict, String _ -> response
  | `Partial_content, _ ->
    if may_be_compressed types response then vary_by_encoding response else response
  | _, String text when String.length text >= min_size && may_be_compressed types response ->
    let response = vary_by_encoding response in
    if not accepted then response
    else
      let compressed = gzip_for_response ?pool text in
      if String.length compressed < String.length text then
        with_compressed_body compressed response
      else response
  | _, Problem _ when accepted -> with_compressed_body (gzip (Response.body_to_string response)) response
  | _, (String _ | Stream _ | Upgrade _ | Problem _) -> response
