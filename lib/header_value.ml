(** Header fields whose value has parameters. *)

let is_token_char = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' -> true
  | '!' | '#' | '$' | '%' | '&' | '\'' | '*' | '+' | '-' | '.' | '^' | '_' | '`' | '|' | '~' -> true
  | _ -> false

let is_blank c = c = ' ' || c = '\t'
let has_control_characters = String.exists (fun c -> (c < ' ' && c <> '\t') || c = '\x7f')

let rec skip allowed text i =
  if i < String.length text && allowed text.[i] then skip allowed text (i + 1) else i

let from text start = String.sub text start (String.length text - start)

let field line =
  let colon = skip is_token_char line 0 in
  if colon = 0 || colon = String.length line || line.[colon] <> ':' || has_control_characters line then None
  else Some (String.lowercase_ascii (String.sub line 0 colon), String.trim (from line (colon + 1)))

let main value =
  let stop = Option.value (String.index_opt value ';') ~default:(String.length value) in
  String.lowercase_ascii (String.trim (String.sub value 0 stop))

(* The text whose opening quote is before [start], and the position after the
   closing one. *)
let quoted value start =
  let text = Buffer.create 64 in
  let rec read i =
    if i = String.length value then None
    else
      match value.[i] with
      | '"' -> Some (Buffer.contents text, i + 1)
      | '\\' when i + 1 < String.length value && (value.[i + 1] = '"' || value.[i + 1] = '\\') ->
        Buffer.add_char text value.[i + 1];
        read (i + 2)
      | c ->
        Buffer.add_char text c;
        read (i + 1)
  in
  read start

let token value start =
  let stop = skip is_token_char value start in
  if stop = start then None else Some (String.sub value start (stop - start), stop)

let parameters value =
  let length = String.length value in
  let rec after i found =
    let i = skip is_blank value i in
    if i = length then Some (List.rev found)
    else if value.[i] <> ';' then None
    else
      let start = skip is_blank value (i + 1) in
      if start = length || value.[start] = ';' then after start found
      else
        match token value start with
        | Some (name, equals) when equals + 1 < length && value.[equals] = '=' ->
          let start = equals + 1 in
          let text = if value.[start] = '"' then quoted value (start + 1) else token value start in
          (match text with
           | Some (text, stop) -> after stop ((String.lowercase_ascii name, text) :: found)
           | None -> None)
        | Some _ | None -> None
  in
  match String.index_opt value ';' with None -> Some [] | Some i -> after i []

let extended value =
  match String.split_on_char '\'' value with
  | [ charset; _language; encoded ] when String.lowercase_ascii charset = "utf-8" ->
    let bytes = Buffer.create (String.length encoded) in
    let rec decode i =
      if i = String.length encoded then Some (Buffer.contents bytes)
      else
        match encoded.[i], Octets.escaped_byte encoded i with
        | _, Some byte ->
          Buffer.add_char bytes byte;
          decode (i + 3)
        | '%', None -> None
        | c, None ->
          Buffer.add_char bytes c;
          decode (i + 1)
    in
    (match decode 0 with
     | Some text when String.is_valid_utf_8 text && not (has_control_characters text) -> Some text
     | Some _ | None -> None)
  | _ -> None

let at_most_one name found =
  match List.filter (fun (other, _) -> String.equal other name) found with
  | [] -> Some None
  | [ (_, value) ] -> Some (Some value)
  | _ :: _ :: _ -> None

let one name found = Option.join (at_most_one name found)
