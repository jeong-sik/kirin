type event = { event : string; data : string; id : string option }

type t = {
  body : Body.t;
  source : Eio.Flow.source_ty Eio.Resource.t;
  chunk : Cstruct.t;  (* for reading from [source] *)
  mutable unread : Cstruct.t;  (* the part of it that has no line yet *)
  mutable is_first_line : bool;
  mutable after_return : bool;  (* the last line has ended with a CR *)
  line : Buffer.t;  (* what there is of the next line *)
  (* What there is of the next event. The id is for the ones after it as well. *)
  mutable name : string;
  data : Buffer.t;
  mutable id : string;
  mutable last_id : string option;
  mutable pause : float option;
}

let chunk_size = 4096

let of_body body =
  {
    body;
    source = Body.source body;
    chunk = Cstruct.create chunk_size;
    unread = Cstruct.empty;
    is_first_line = true;
    after_return = false;
    line = Buffer.create 256;
    name = "";
    data = Buffer.create 256;
    id = "";
    last_id = None;
    pause = None;
  }

let last_id t = t.last_id
let pause t = t.pause

(* The position of the first CR or LF, or the length. *)
let line_length data =
  let rec go i =
    if i = Cstruct.length data then i
    else match Cstruct.get_char data i with '\r' | '\n' -> i | _ -> go (i + 1)
  in
  go 0

(* A line ends with CR LF, LF, or CR. It is there when the CR is: the LF behind it may
   come with the next event, and is skipped then. *)
let rec read_line t =
  if Cstruct.length t.unread = 0 then
    t.unread <- Cstruct.sub t.chunk 0 (Eio.Flow.single_read t.source t.chunk);
  if t.after_return && Cstruct.get_char t.unread 0 = '\n' then
    t.unread <- Cstruct.shift t.unread 1;
  t.after_return <- false;
  let length = line_length t.unread in
  Buffer.add_string t.line (Cstruct.to_string ~len:length t.unread);
  let limit = Body.limit t.body in
  if Buffer.length t.line + Buffer.length t.data > limit then
    Body.fail t.body (Too_large { limit });
  if length = Cstruct.length t.unread then begin
    t.unread <- Cstruct.empty;
    read_line t
  end
  else begin
    t.after_return <- Cstruct.get_char t.unread length = '\r';
    t.unread <- Cstruct.shift t.unread (length + 1);
    let line = Buffer.contents t.line in
    Buffer.clear t.line;
    line
  end

let byte_order_mark = "\xEF\xBB\xBF"

let without_mark line =
  if String.starts_with ~prefix:byte_order_mark line then
    let length = String.length byte_order_mark in
    String.sub line length (String.length line - length)
  else line

(* ["name: value"]. One space after the colon does not belong to the value. A comment
   has an empty name. *)
let split line =
  match String.index_opt line ':' with
  | None -> line, ""
  | Some colon ->
    let after = colon + 1 in
    let start = if after < String.length line && line.[after] = ' ' then after + 1 else after in
    String.sub line 0 colon, String.sub line start (String.length line - start)

let is_number text = text <> "" && String.for_all (function '0' .. '9' -> true | _ -> false) text
let milliseconds_per_second = 1000.

let add_field t line =
  match split line with
  | "data", value ->
    Buffer.add_string t.data value;
    Buffer.add_char t.data '\n'
  | "event", value -> t.name <- value
  | "id", value -> if not (String.contains value '\000') then begin t.id <- value; t.last_id <- Some value end
  | "retry", value ->
    if is_number value then t.pause <- Some (float_of_string value /. milliseconds_per_second)
  | _ -> ()

(* A blank line ends the event. Without data there is none, but its id counts. *)
let finish_event t =
  t.last_id <- (if t.id = "" then None else Some t.id);
  let event = if t.name = "" then "message" else t.name in
  let data = Buffer.contents t.data in
  t.name <- "";
  Buffer.clear t.data;
  if data = "" then None
  else Some { event; data = String.sub data 0 (String.length data - 1); id = t.last_id }

let rec next t =
  match read_line t with
  | exception End_of_file -> None
  | line -> (
    let line = if t.is_first_line then without_mark line else line in
    t.is_first_line <- false;
    if line <> "" then begin
      add_field t line;
      next t
    end
    else
      match finish_event t with
      | Some event -> Some event
      | None -> next t)

let rec iter fn t =
  match next t with
  | None -> ()
  | Some event ->
    fn event;
    iter fn t
