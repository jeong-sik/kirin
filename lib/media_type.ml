module Endings = Map.Make (String)
module Types = Set.Make (String)

type table = {
  by_ending : string Endings.t;  (* the Content-Type for [".css"] *)
  compressing : Types.t;  (* in addition to the ones that [is_text] knows *)
}

let unknown = "application/octet-stream"

let is_text media_type =
  String.starts_with ~prefix:"text/" media_type
  || String.ends_with ~suffix:"+json" media_type
  || String.ends_with ~suffix:"+xml" media_type

let is_ending ext =
  String.length ext > 1 && String.rindex_opt ext '.' = Some 0 && not (String.contains ext '/')

let is_media_type text =
  Kirin_http.Field.is_valid ("content-type", text)
  &&
  match String.split_on_char '/' (Header_value.main text) with
  | [ kind; name ] -> Kirin_http.Field.is_token kind && Kirin_http.Field.is_token name
  | _ -> false

let add ~ext ?(compresses = false) content_type table =
  if not (is_ending ext) then
    invalid_arg (Printf.sprintf "Media_type.add: %S is not an ending such as \".css\"" ext);
  if not (is_media_type content_type) then
    invalid_arg (Printf.sprintf "Media_type.add: %S is not a type such as \"text/css\"" content_type);
  {
    by_ending = Endings.add (String.lowercase_ascii ext) content_type table.by_ending;
    compressing =
      (if compresses then Types.add (Header_value.main content_type) table.compressing
       else table.compressing);
  }

let find table name =
  Some
    (Option.value
       (Endings.find_opt (String.lowercase_ascii (Filename.extension name)) table.by_ending)
       ~default:unknown)

let of_name table name = Option.value (find table name) ~default:unknown

let compresses table content_type =
  let media_type = Header_value.main content_type in
  is_text media_type || Types.mem media_type table.compressing

let text =
  [
    ".html", "text/html";
    ".htm", "text/html";
    ".css", "text/css";
    (* RFC 9239. Browsers run a module only when it has the type of a script. *)
    ".js", "text/javascript";
    ".mjs", "text/javascript";
    ".txt", "text/plain";
    ".md", "text/markdown";
    ".csv", "text/csv";
    ".tsv", "text/tab-separated-values";
    ".ics", "text/calendar";
    ".vcf", "text/vcard";
    ".vtt", "text/vtt";
  ]

(* These have no charset: JSON is always UTF-8 (RFC 8259, 8.1), XML names its
   encoding in its first line, and browsers compile WebAssembly while it arrives
   only when the type stands there alone. *)
let compressing =
  [
    ".json", "application/json";
    ".map", "application/json";
    ".xml", "application/xml";
    ".yaml", "application/yaml";
    ".yml", "application/yaml";
    ".wasm", "application/wasm";
    ".rtf", "application/rtf";
    ".ttf", "font/ttf";
    ".otf", "font/otf";
    ".eot", "application/vnd.ms-fontobject";
    ".ico", "image/vnd.microsoft.icon";
    ".bmp", "image/bmp";
  ]

let others =
  [
    ".svg", "image/svg+xml";
    ".xhtml", "application/xhtml+xml";
    ".rss", "application/rss+xml";
    ".atom", "application/atom+xml";
    ".webmanifest", "application/manifest+json";
    ".jsonld", "application/ld+json";
    ".geojson", "application/geo+json";
    ".png", "image/png";
    ".apng", "image/apng";
    ".jpg", "image/jpeg";
    ".jpeg", "image/jpeg";
    ".gif", "image/gif";
    ".webp", "image/webp";
    ".avif", "image/avif";
    ".tif", "image/tiff";
    ".tiff", "image/tiff";
    ".woff", "font/woff";
    ".woff2", "font/woff2";
    ".mp3", "audio/mpeg";
    ".m4a", "audio/mp4";
    ".aac", "audio/aac";
    ".ogg", "audio/ogg";
    ".oga", "audio/ogg";
    ".opus", "audio/ogg";
    ".flac", "audio/flac";
    ".wav", "audio/wav";
    ".weba", "audio/webm";
    ".mp4", "video/mp4";
    ".m4v", "video/mp4";
    ".webm", "video/webm";
    ".ogv", "video/ogg";
    ".mov", "video/quicktime";
    ".pdf", "application/pdf";
    ".epub", "application/epub+zip";
    ".zip", "application/zip";
    ".gz", "application/gzip";
    ".7z", "application/x-7z-compressed";
    ".tar", "application/x-tar";
    ".doc", "application/msword";
    ".xls", "application/vnd.ms-excel";
    ".ppt", "application/vnd.ms-powerpoint";
    ".docx", "application/vnd.openxmlformats-officedocument.wordprocessingml.document";
    ".xlsx", "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet";
    ".pptx", "application/vnd.openxmlformats-officedocument.presentationml.presentation";
  ]

(* The name that scripts had before RFC 9239, for responses that still use it. *)
let old_script = "application/javascript"

let default =
  let empty = { by_ending = Endings.empty; compressing = Types.singleton old_script } in
  let add_all ?compresses list table =
    List.fold_left (fun table (ext, media_type) -> add ~ext ?compresses media_type table) table list
  in
  empty
  |> add_all (List.map (fun (ext, media_type) -> ext, media_type ^ "; charset=utf-8") text)
  |> add_all ~compresses:true compressing
  |> add_all others
