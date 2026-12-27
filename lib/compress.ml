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

(* -- Codings ------------------------------------------------------------- *)

type coding = {
  name : string;  (* in lower case *)
  encode : string -> string;
  for_response : between:(unit -> unit) -> string -> string;
  has_steps : bool;  (* whether [for_response] calls [between] during a long text *)
}

let gzip =
  {
    name = "gzip";
    encode = (fun text -> gzip_in_steps ~window:(clean_window ()) ~between:ignore text);
    (* Without a clean window, which would cost every response something. So the same text can
       become other bytes the next time, under the same tag: see compress.mli. *)
    for_response = (fun ~between text -> gzip_in_steps ~window:(window ()) ~between text);
    has_steps = true;
  }

(* What Accept-Encoding calls a body without a coding, and all that it does not name. *)
let identity = "identity"
let any = "*"

(* RFC 9110, 8.4.1: the case does not matter, and x-gzip is gzip. *)
let canonical name =
  match String.lowercase_ascii name with
  | "x-gzip" -> gzip.name
  | name -> name

let coding name encode =
  let name = canonical name in
  if (not (Kirin_http.Field.is_token name)) || List.mem name [ identity; any ] then
    invalid_arg (Printf.sprintf "Kirin.Compress.coding: %S is not the name of a coding" name);
  { name; encode; for_response = (fun ~between:_ text -> encode text); has_steps = false }

let encode coding text = coding.encode text
let name coding = coding.name

let distinct codings =
  let names = List.map name codings in
  if List.length (List.sort_uniq String.compare names) < List.length names then
    invalid_arg
      ("Kirin.Compress: two of these codings have the same name: " ^ String.concat ", " names);
  codings

(* The other domain does not hear that the request was cancelled, so this says it between two
   steps. The weight says that this needs all of that domain, so it gets no thread there. *)
let in_pool pool compress =
  let is_over = Atomic.make false in
  let between () =
    Eio.Fiber.yield ();
    if Atomic.get is_over then raise Exit
  in
  Fun.protect
    (fun () -> Eio.Executor_pool.submit_exn pool ~weight:1.0 (fun () -> compress ~between))
    ~finally:(fun () -> Atomic.set is_over true)

(* The body in this coding, if it is smaller. The one that is there is good as it is, so the
   client gets it when a function of the application fails. *)
let smaller ?pool coding text =
  let compress ~between = coding.for_response ~between text in
  let compress_here () = compress ~between:With_or_without_eio.yield in
  let compress_long () =
    match pool with
    | Some pool -> in_pool pool compress
    | None when coding.has_steps -> compress_here ()
    | None -> With_or_without_eio.compute compress_here
  in
  match if String.length text > step then compress_long () else compress_here () with
  | compressed ->
    if String.length compressed < String.length text then Some compressed else None
  | exception exn ->
    let backtrace = Printexc.get_raw_backtrace () in
    if With_or_without_eio.is_cancelled () then Printexc.raise_with_backtrace exn backtrace;
    Logger.error ~backtrace "Not compressed with %s, because that failed: %s" coding.name
      (Printexc.to_string exn);
    None

(* -- What the client takes ------------------------------------------------ *)

let accepted (req : Request.t) codings =
  let asked =
    List.concat_map Weighted_list.parse (Http.Header.get_multi req.headers "accept-encoding")
    |> List.map (fun (name, weight) -> canonical name, weight)
  in
  let weight name =
    match List.assoc_opt name asked with
    | Some weight -> Some weight
    | None -> List.assoc_opt any asked
  in
  let as_it_is = Option.value (weight identity) ~default:0 in
  codings
  |> List.filter_map (fun coding ->
       match weight coding.name with
       | Some weight when weight > 0 && weight >= as_it_is -> Some (weight, coding)
       | Some _ | None -> None)
  |> List.stable_sort (fun (a, _) (b, _) -> Int.compare b a)
  |> List.map snd

(* -- Tags ------------------------------------------------------------------ *)

let suffix coding = "-" ^ coding.name

(* Also of a weak tag. A cache that has the compressed form only, and asks for a
   client that cannot read it, must not hear that this form is good. *)
let compressed_tag tag coding = Etag.map (fun text -> text ^ suffix coding) tag

let original_tag (Etag.Strong text | Etag.Weak text as tag) coding =
  let suffix = suffix coding in
  let length = String.length text - String.length suffix in
  if String.ends_with ~suffix text then
    Some (Etag.map (fun text -> String.sub text 0 length) tag)
  else None

(* All in one line: a handler that reads the field by itself may look at one only. *)
let add_to_list name members headers =
  if members = [] then headers
  else Http.Header.update_all headers name (fun lines -> [ String.concat ", " (lines @ members) ])

let if_match = "if-match"
let if_none_match = "if-none-match"
let if_unmodified_since = "if-unmodified-since"

(* The request with the tags of compressed bodies as its handler knows them, beside those that
   the client has sent. *)
let for_handler codings ~accepted (req : Request.t) =
  let { Request.headers; meth; _ } = req in
  let reads = Precondition.reads meth in
  let originals name codings =
    List.concat_map Etag.parse_list (Http.Header.get_multi headers name)
    |> List.concat_map (fun tag -> List.filter_map (original_tag tag) codings)
    |> List.map Etag.to_string
  in
  (* A condition is about the form that this request selects (RFC 9110, 13.1.1). So a client
     that does not take a coding now does not hear that its copy in that coding is still good.
     For a change it only counts which version the client has read, in whatever form. *)
  let expected = originals if_match (if reads then accepted else codings) in
  let known = originals if_none_match accepted in
  (* The client may have the beginning of a compressed body. The rest of that one is not kept,
     and a part of the plain one would not fit. A server may ignore Range (14.2), so this client
     gets all of the body. A date does not say which form it has, both have the same (13.1.4). *)
  let has_a_compressed_part =
    expected <> []
    || accepted <> []
       && Http.Header.mem headers if_unmodified_since
       && not (Http.Header.mem headers if_match)
  in
  let headers = headers |> add_to_list if_match expected |> add_to_list if_none_match known in
  let headers =
    if reads && has_a_compressed_part then Http.Header.remove headers "range" else headers
  in
  Request.with_headers headers req

let etag_of response = Option.bind (Response.header "etag" response) Etag.parse

(* A 304 names the version that the client has, so that a cache with several
   knows which one is meant (RFC 9111, 4.3.4). With several of them it is the best one, as in
   a 200. *)
let name_what_the_client_has accepted (req : Request.t) response =
  match etag_of response with
  | None -> response
  | Some tag ->
    let forms = List.map (compressed_tag tag) accepted @ [ tag ] in
    List.find_opt (Precondition.is_known req.headers) forms
    |> Option.fold ~none:response ~some:(fun form -> Etag.set form response)

(* -- The middleware ---------------------------------------------------------- *)

let vary = "vary"

let vary_by_encoding (response : Response.t) =
  let named = Kirin_http.Field.members response.headers vary in
  if List.mem "accept-encoding" named || List.mem "*" named then response
  else { response with headers = add_to_list vary [ "Accept-Encoding" ] response.headers }

let may_be_compressed types (response : Response.t) =
  (not (Http.Header.mem response.headers "content-encoding"))
  && (not (List.mem "no-transform" (Kirin_http.Field.members response.headers "cache-control")))
  && Option.fold (Response.header "content-type" response) ~none:false
       ~some:(Media_type.compresses types)

(* What the handler has said about the other bytes, with the digests of RFC 9530 and the ones
   before it. There are no parts of these bytes, because they are not kept. *)
let about_other_bytes =
  [
    "content-length"; "accept-ranges"; "content-digest"; "repr-digest"; "digest"; "content-md5";
    "etag";
  ]

let with_compressed_body coding (response : Response.t) body : Response.t =
  let headers = List.fold_left Http.Header.remove response.headers about_other_bytes in
  let headers = Http.Header.replace headers "content-encoding" coding.name in
  let compressed = { response with headers; body = String body } in
  Option.fold (etag_of response) ~none:compressed ~some:(fun tag ->
    Etag.set (compressed_tag tag coding) compressed)

let default_min_size = 1024

let middleware ?(codings = [ gzip ]) ?(min_size = default_min_size)
    ?(types = Media_type.default) ?pool handler =
  let codings = distinct codings in
  fun (req : Request.t) ->
    let accepted = accepted req codings in
    let response : Response.t = handler (for_handler codings ~accepted req) in
    match response.status, response.body with
    | `Not_modified, _ -> name_what_the_client_has accepted req (vary_by_encoding response)
    | `No_content, _ -> response
    | `Partial_content, _ ->
      if may_be_compressed types response then vary_by_encoding response else response
    | _, String text when String.length text >= min_size && may_be_compressed types response
      -> (
        let response = vary_by_encoding response in
        match accepted with
        | [] -> response
        | best :: _ ->
          Option.fold (smaller ?pool best text) ~none:response
            ~some:(with_compressed_body best response))
    | _, (String _ | Stream _ | Upgrade _ | Problem _) -> response
