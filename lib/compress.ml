(** Response compression middleware *)

(** Compression algorithms *)
type algorithm =
  | Gzip
  | Deflate

(* Accept-Encoding (RFC 9110 §12.5.3) is a list of codings, each with an
   optional weight. The parser before this one compared whole list
   elements with "gzip" and "deflate": it ignored a coding written in
   another case (GZIP) or with a weight (gzip;q=0.5). That is also why it
   never compressed for gzip;q=0. This one reads names case-insensitively,
   reads weights, "*" and the "x-gzip" alias, and picks the acceptable
   coding with the highest weight. *)

(** Weights in thousandths: a qvalue has at most three decimals, so an
    [int] holds every weight exactly. *)
let max_weight = 1000

(** The weight of [s] if it is RFC 9110 §12.4.2 qvalue syntax:
    [( "0" [ "." 0*3DIGIT ] ) / ( "1" [ "." 0*3("0") ] )]. Anything else
    ([inf], [1_0], [0x1], [nan], [1.5], a sign, a space) is [None]. *)
let parse_qvalue s =
  let len = String.length s in
  let is_digit c = c >= '0' && c <= '9' in
  if len = 0 || len > String.length "0.000" then None
  else
    let decimals =
      if len = 1 then Some ""
      else if s.[1] = '.' then Some (String.sub s 2 (len - 2))
      else None
    in
    match s.[0], decimals with
    | '0', Some d when String.for_all is_digit d ->
      (* Right-pad to three digits: "0.5" is 500 thousandths. *)
      Some (int_of_string (d ^ String.make (3 - String.length d) '0'))
    | '1', Some d when String.for_all (fun c -> c = '0') d -> Some max_weight
    | _, (Some _ | None) -> None

(** What an Accept-Encoding element names, as far as this module cares. *)
type coding =
  | Supported of algorithm
  | Any  (** "*": every coding the field does not name *)
  | Unsupported  (** identity, br, zstd, ... *)

let coding_of_name name =
  match String.lowercase_ascii name with
  | "gzip" | "x-gzip" -> Supported Gzip  (* RFC 9110 §8.4.1.3: x-gzip is gzip *)
  | "deflate" -> Supported Deflate
  | "*" -> Any
  | _ -> Unsupported

(** One list element: a coding and an optional ["q=" qvalue] weight
    (default 1). [None] for an empty element, or for one whose parameters
    are not exactly one valid weight: such an element accepts nothing. *)
let parse_element raw =
  match List.map String.trim (String.split_on_char ';' raw) with
  | [] | "" :: _ -> None
  | [ name ] -> Some (coding_of_name name, max_weight)
  | [ name; param ] ->
    let param_len = String.length param in
    if param_len >= 2 && (param.[0] = 'q' || param.[0] = 'Q') && param.[1] = '=' then
      Option.map
        (fun weight -> (coding_of_name name, weight))
        (parse_qvalue (String.sub param 2 (param_len - 2)))
    else None
  | _ :: _ :: _ :: _ -> None

(** The weight the elements give [algo]: from the first element that
    names it, else from the first "*", else [None] (not acceptable). *)
let weight_for elements algo =
  let named =
    List.find_map
      (fun (coding, weight) ->
        match coding with
        | Supported a -> if a = algo then Some weight else None
        | Any | Unsupported -> None)
      elements
  in
  match named with
  | Some _ -> named
  | None ->
    List.find_map
      (fun (coding, weight) ->
        match coding with
        | Any -> Some weight
        | Supported _ | Unsupported -> None)
      elements

(** Codings this module can produce, in the order used to break a tie. *)
let server_preference = [ Gzip; Deflate ]

(** Parse Accept-Encoding header and return the acceptable algorithm with
    the highest weight; a tie goes to the earlier one in
    [server_preference]. A weight of 0 means not acceptable. *)
let parse_accept_encoding header_value =
  let elements = List.filter_map parse_element (String.split_on_char ',' header_value) in
  let better best algo =
    match weight_for elements algo with
    | None | Some 0 -> best
    | Some weight -> (
        match best with
        | Some (_, best_weight) when weight <= best_weight -> best
        | Some _ | None -> Some (algo, weight))
  in
  List.fold_left better None server_preference |> Option.map fst

(** Content types that should not be compressed *)
let skip_compression_for content_type =
  let ct = String.lowercase_ascii content_type in
  (* Already compressed formats *)
  String.length ct >= 5 && String.sub ct 0 5 = "image" ||
  String.length ct >= 5 && String.sub ct 0 5 = "video" ||
  String.length ct >= 5 && String.sub ct 0 5 = "audio" ||
  (* Compressed archives *)
  let ends_with s suffix =
    let sl = String.length s and sufl = String.length suffix in
    sl >= sufl && String.sub s (sl - sufl) sufl = suffix
  in
  ends_with ct "/zip" || ends_with ct "/gzip" ||
  ends_with ct "/x-gzip" || ends_with ct "/x-compress"

(** Compress string using gzip *)
let compress_gzip input =
  let input_len = String.length input in
  if input_len = 0 then input
  else begin
    (* Use Gz module with String source and Buffer destination *)
    let output_buf = Buffer.create (input_len / 2 + 64) in
    let q = De.Queue.create 4096 in
    let w = De.Lz77.make_window ~bits:15 in

    let encoder = Gz.Def.encoder
      (`String input)
      (`Buffer output_buf)
      ~mtime:0l
      Gz.Unix
      ~q ~w
      ~level:6
    in

    let rec loop encoder =
      match Gz.Def.encode encoder with
      | `Await encoder -> loop encoder
      | `Flush encoder -> loop encoder
      | `End _encoder -> ()
    in
    loop encoder;
    Buffer.contents output_buf
  end

(** Compress string using deflate (zlib) *)
let compress_deflate input =
  let input_len = String.length input in
  if input_len = 0 then input
  else begin
    (* Use Zl module with String source and Buffer destination *)
    let output_buf = Buffer.create (input_len / 2 + 64) in
    let q = De.Queue.create 4096 in
    let w = De.Lz77.make_window ~bits:15 in

    let encoder = Zl.Def.encoder
      (`String input)
      (`Buffer output_buf)
      ~q ~w
      ~level:6
    in

    let rec loop encoder =
      match Zl.Def.encode encoder with
      | `Await encoder -> loop encoder
      | `Flush encoder -> loop encoder
      | `End _encoder -> ()
    in
    loop encoder;
    Buffer.contents output_buf
  end

(** Compress using specified algorithm *)
let compress algo input =
  match algo with
  | Gzip -> compress_gzip input
  | Deflate -> compress_deflate input

(** Get Content-Encoding header value for algorithm *)
let content_encoding_of = function
  | Gzip -> "gzip"
  | Deflate -> "deflate"

(** Minimum size to compress (smaller payloads don't benefit) *)
let min_compress_size = 1024

(** Compression middleware *)
let middleware ?(min_size = min_compress_size) : (Request.t -> Response.t) -> (Request.t -> Response.t) =
  fun handler req ->
    let resp = handler req in
    
    match Response.body resp with
    | Response.Stream _ | Response.Producer _ -> resp (* Streaming compression not yet supported *)
    | Response.String body ->
      let body_len = String.length body in

      (* Skip if body is too small *)
      if body_len < min_size then resp
      else
        (* Check if content type should be compressed *)
        let content_type =
          Response.header "content-type" resp
          |> Option.value ~default:"text/plain"
        in
        if skip_compression_for content_type then resp
        else
          (* Check Accept-Encoding *)
          match Request.header "accept-encoding" req with
          | None -> resp
          | Some accept_encoding ->
            match parse_accept_encoding accept_encoding with
            | None -> resp
            | Some algo ->
              (* Compress the body *)
              let compressed = compress algo body in
              let compressed_len = String.length compressed in

              (* Only use compression if it actually reduces size *)
              if compressed_len >= body_len then resp
              else
                Response.make ~status:(Response.status resp)
                  ~headers:(Response.headers resp)
                  (`String compressed)
                |> Response.with_header "content-encoding" (content_encoding_of algo)
                |> Response.with_header "vary" "Accept-Encoding"
