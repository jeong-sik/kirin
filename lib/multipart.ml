(** Forms that can have files: RFC 7578 for the parts, RFC 2046 for the
    delimiters between them. *)

(** {1 Limits and errors} *)

type limits = {
  max_parts : int;
  max_header_bytes : int;
  max_field_bytes : int;
  max_bytes : int;
}

let kib = 1024
let mib = 1024 * kib

let default_limits =
  { max_parts = 1000; max_header_bytes = 16 * kib; max_field_bytes = mib; max_bytes = 10 * mib }

type error =
  | Not_multipart
  | Bad_boundary
  | Too_many_parts of { max_parts : int }
  | Header_too_large of { max_header_bytes : int }
  | Field_too_large of { name : string; max_field_bytes : int }
  | Too_large of { max_bytes : int }
  | Cut_off
  | Malformed_part

let error_message = function
  | Not_multipart -> "the Content-Type is not multipart/form-data"
  | Bad_boundary -> "the Content-Type has no valid boundary"
  | Too_many_parts { max_parts } -> Printf.sprintf "more than %d parts" max_parts
  | Header_too_large { max_header_bytes } ->
    Printf.sprintf "the header of a part has more than %d bytes" max_header_bytes
  | Field_too_large { max_field_bytes; name = _ } ->
    Printf.sprintf "a field has more than %d bytes" max_field_bytes
  | Too_large { max_bytes } -> Printf.sprintf "more than %d bytes" max_bytes
  | Cut_off -> "the body ends before its closing delimiter"
  | Malformed_part -> "the header of a part is malformed"

let status : error -> Http.Status.t = function
  | Not_multipart -> `Unsupported_media_type
  | Too_many_parts _ | Header_too_large _ | Field_too_large _ | Too_large _ -> `Request_entity_too_large
  | Bad_boundary | Cut_off | Malformed_part -> `Bad_request

exception Failed of error

let fail error = raise (Failed error)

(** {1 Headers} *)

let max_boundary_length = 70

let is_boundary_char = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' -> true
  | '\'' | '(' | ')' | '+' | '_' | ',' | '-' | '.' | '/' | ':' | '=' | '?' | ' ' -> true
  | _ -> false

let is_boundary text =
  let length = String.length text in
  length > 0 && length <= max_boundary_length
  && String.for_all is_boundary_char text
  && text.[length - 1] <> ' '

let boundary_of req =
  match Request.content_type req with
  | Some value when Header_value.main value = "multipart/form-data" ->
    (match Option.bind (Header_value.parameters value) (Header_value.one "boundary") with
     | Some boundary when is_boundary boundary -> Ok boundary
     | Some _ | None -> Error Bad_boundary)
  | Some _ | None -> Error Not_multipart

(* [filename] is still what the client wrote. *)
type header = { field : string; filename : string option; content_type : string option }

let ( let* ) = Option.bind

let parse_header lines =
  let fields = List.map Header_value.field lines in
  let* fields = if List.mem None fields then None else Some (List.filter_map Fun.id fields) in
  let* disposition = Header_value.one "content-disposition" fields in
  let* content_type = Header_value.at_most_one "content-type" fields in
  let* parameters =
    if Header_value.main disposition = "form-data" then Header_value.parameters disposition else None
  in
  let* field = Header_value.one "name" parameters in
  let* plain = Header_value.at_most_one "filename" parameters in
  let* extended = Header_value.at_most_one "filename*" parameters in
  let* filename =
    match extended with
    | Some value -> Option.map Option.some (Header_value.extended value)
    | None -> Some plain
  in
  Some
    { field = Octets.to_utf_8 field;
      filename = Option.map Octets.to_utf_8 filename;
      content_type = Option.map Octets.to_utf_8 content_type }

let without_directories path =
  let start =
    match String.rindex_opt path '/', String.rindex_opt path '\\' with
    | None, None -> 0
    | Some i, None | None, Some i -> i + 1
    | Some i, Some j -> max i j + 1
  in
  match String.sub path start (String.length path - start) with "." | ".." -> "" | name -> name

(** {1 Reading} *)

type reader = {
  input : Eio.Buf_read.t;
  delimiter : string;  (** A line break, two hyphens and the boundary. *)
  limits : limits;
  mutable taken : int;  (** How many bytes of the body have been read. *)
  mutable at_line_start : bool;
      (** Nothing has been read since the last line break, which counts as the
          one of the delimiter. *)
}

(* A failure changes nothing here and in {!take}, so the next attempt fails in the
   same way: {!iter} returns the error also when the function that read the part
   caught the exception. *)
let consume reader count =
  let { max_bytes; _ } = reader.limits in
  if count > max_bytes - reader.taken then fail (Too_large { max_bytes });
  Eio.Buf_read.consume reader.input count;
  reader.taken <- reader.taken + count

(* The buffer has too little to go on. Afterwards it has more, or the end of the
   body has been seen, which may be enough to go on, once. *)
let wait_for_more reader =
  if Eio.Buf_read.eof_seen reader.input then fail Cut_off;
  try Eio.Buf_read.ensure reader.input (Eio.Buf_read.buffered_bytes reader.input + 1)
  with End_of_file -> ()

let rec index_of_cr buffer i =
  if i = Cstruct.length buffer then None
  else if Cstruct.get_char buffer i = '\r' then Some i
  else index_of_cr buffer (i + 1)

(** {2 Delimiters} *)

type delimiter = Next_part | Closing

(* What starts at a line break. *)
type line =
  | Delimiter of delimiter * int  (** With the position after its line. *)
  | Content  (** Something else, even when it starts with the same characters. *)
  | Undecided  (** The buffer ends too early to tell. *)

(* Blanks after a delimiter are what a mail server may add on the way, and a line
   of mail has at most 998 characters (RFC 5322, 2.1.1). *)
let max_blanks = 998

(* What the line is whose boundary ends before [start]. A delimiter goes on with
   two hyphens, if it is the closing one, and with blanks up to a line break. The
   closing one may also end the body. *)
let after_boundary buffer start ~ended =
  let length = Cstruct.length buffer in
  let is char i = i < length && Cstruct.get_char buffer i = char in
  let rec rest delimiter i =
    if (is ' ' i || is '\t' i) && i - start < max_blanks then rest delimiter (i + 1)
    else if is '\r' i && is '\n' (i + 1) then Delimiter (delimiter, i + 2)
    else if i < length && not (is '\r' i && i + 1 = length) then Content
    else if not ended then Undecided
    else match delimiter with Closing -> Delimiter (Closing, length) | Next_part -> Content
  in
  if is '-' start && is '-' (start + 1) then rest Closing (start + 2)
  else if is '-' start && start + 1 = length && not ended then Undecided
  else rest Next_part start

(* What starts at [i]. [known] is how much of the delimiter is before [i]. *)
let line_at reader buffer i ~known ~ended =
  let rec compare k =
    if known + k = String.length reader.delimiter then after_boundary buffer (i + k) ~ended
    else if i + k = Cstruct.length buffer then if ended then Content else Undecided
    else if Cstruct.get_char buffer (i + k) = reader.delimiter.[known + k] then compare (k + 1)
    else Content
  in
  compare 0

let line_break = "\r\n"

type found = Bytes of int | End of delimiter

(* The content at the front of the buffer, or the delimiter that was there. A
   delimiter has a line break only at its start and at its end, so what was
   compared with one is passed over once more and no further. *)
let rec look reader =
  let buffer = Eio.Buf_read.peek reader.input in
  let ended = Eio.Buf_read.eof_seen reader.input in
  let bytes = function
    | 0 ->
      wait_for_more reader;
      look reader
    | count ->
      reader.at_line_start <- false;
      Bytes count
  in
  let delimiter found ~stop =
    consume reader stop;
    End found
  in
  let rec from i =
    match index_of_cr buffer i with
    | None -> bytes (Cstruct.length buffer)
    | Some i ->
      (match line_at reader buffer i ~known:0 ~ended with
       | Content -> from (i + 1)
       | Delimiter (found, stop) when i = 0 -> delimiter found ~stop
       | Delimiter _ | Undecided -> bytes i)
  in
  let line =
    if reader.at_line_start then line_at reader buffer 0 ~known:(String.length line_break) ~ended
    else Content
  in
  match line with
  | Content -> from 0
  | Undecided -> bytes 0
  | Delimiter (found, stop) -> delimiter found ~stop

(** {2 Header lines} *)

(* A line of the header without its line break. [room] is how many bytes the
   header may still have. *)
let header_line reader ~room =
  let rec from i =
    let buffer = Eio.Buf_read.peek reader.input in
    let stop = Option.value (index_of_cr buffer i) ~default:(Cstruct.length buffer) in
    if stop + String.length line_break > room then
      fail (Header_too_large { max_header_bytes = reader.limits.max_header_bytes })
    else if stop + 1 >= Cstruct.length buffer then begin
      wait_for_more reader;
      from stop
    end
    else if Cstruct.get_char buffer (stop + 1) = '\n' then begin
      let line = Cstruct.to_string ~len:stop buffer in
      consume reader (stop + String.length line_break);
      line
    end
    else fail Malformed_part
  in
  from 0

let header reader =
  let rec lines room before =
    match header_line reader ~room with
    | "" -> List.rev before
    | line -> lines (room - String.length line - String.length line_break) (line :: before)
  in
  match parse_header (lines reader.limits.max_header_bytes []) with
  | Some header -> header
  | None -> fail Malformed_part

(** {2 Content} *)

type content = {
  reader : reader;
  limited : string option;  (** The name of a field that is not a file. *)
  mutable length : int;  (** How many bytes of it have been read. *)
  mutable next : found option;  (** What {!look} found, less what was taken of it. *)
  mutable closed : bool;  (** The function that got the part is done. *)
}

let start_content reader ~limited =
  reader.at_line_start <- true;
  { reader; limited; length = 0; next = None; closed = false }

let next content =
  match content.next with
  | Some found -> found
  | None ->
    let found = look content.reader in
    content.next <- Some found;
    found

(* When [count] goes over both limits, the error is about the one that comes first
   in the body, however many bytes are taken at once. *)
let take content count ~of_:available =
  let { max_field_bytes; max_bytes; _ } = content.reader.limits in
  let room = max_field_bytes - content.length in
  (match content.limited with
   | Some name when count > room && room <= max_bytes - content.reader.taken ->
     fail (Field_too_large { name; max_field_bytes })
   | Some _ | None -> ());
  consume content.reader count;
  content.length <- content.length + count;
  content.next <- (if count = available then None else Some (Bytes (available - count)))

(* Skips what is left, up to the end of this delimiter. *)
let rec skip content =
  match next content with
  | Bytes count ->
    take content count ~of_:count;
    skip content
  | End delimiter -> delimiter

module Body = struct
  type t = content

  let read_methods = []

  let single_read content buffer =
    if content.closed then
      invalid_arg "Multipart: the body of a part was read after its function had returned";
    match next content with
    | End _ -> raise End_of_file
    | Bytes available ->
      let count = min available (Cstruct.length buffer) in
      Cstruct.blit (Eio.Buf_read.peek content.reader.input) 0 buffer 0 count;
      take content count ~of_:available;
      count
end

let body_handler = Eio.Flow.Pi.source (module Body)

(** {1 Forms} *)

type part = {
  name : string;
  filename : string option;
  content_type : string option;
  body : Eio.Flow.source_ty Eio.Resource.t;
}

type file = { filename : string; content_type : string option; content : string }
type t = { fields : (string * string) list; files : (string * file) list }

let read_part reader f =
  let { field = name; filename; content_type } = header reader in
  let content = start_content reader ~limited:(if Option.is_none filename then Some name else None) in
  let input_left_empty =
    match filename with
    | Some "" -> (match next content with End _ -> true | Bytes _ -> false)
    | Some _ | None -> false
  in
  if not input_left_empty then
    Fun.protect
      ~finally:(fun () -> content.closed <- true)
      (fun () ->
        f
          { name;
            filename = Option.map without_directories filename;
            content_type;
            body = Eio.Resource.T (content, body_handler) });
  skip content

let read_parts limits boundary input f =
  let reader =
    { input; delimiter = line_break ^ "--" ^ boundary; limits; taken = 0; at_line_start = true }
  in
  let rec parts before = function
    | Closing -> ()
    | Next_part when before >= limits.max_parts ->
      fail (Too_many_parts { max_parts = limits.max_parts })
    | Next_part -> parts (before + 1) (read_part reader f)
  in
  let before_the_first = start_content reader ~limited:None in
  match parts 0 (skip before_the_first) with () -> Ok () | exception Failed error -> Error error

(* In pieces, so that there is no second copy of the body. *)
let from_text body = Eio.Buf_read.of_flow ~max_size:max_int (Eio.Flow.string_source body)

let iter ?(limits = default_limits) (req : Request.t) f =
  Result.bind (boundary_of req) (fun boundary ->
      let input = match req.cached_body with Some body -> from_text body | None -> req.body_source in
      read_parts limits boundary input f)

let read ?(limits = default_limits) req =
  Result.bind (boundary_of req) (fun boundary ->
      let fields = ref [] and files = ref [] in
      let keep { name; filename; content_type; body } =
        let content = Eio.Flow.read_all body in
        match filename with
        | None -> fields := (name, Octets.to_utf_8 content) :: !fields
        | Some filename -> files := (name, { filename; content_type; content }) :: !files
      in
      read_parts limits boundary (from_text (Request.body req)) keep
      |> Result.map (fun () -> { fields = List.rev !fields; files = List.rev !files }))
