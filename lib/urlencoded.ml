(** [name=value] pairs as the URL standard reads them.
    https://url.spec.whatwg.org/#urlencoded-parsing *)

type error = Too_many_fields of { max_fields : int }

let error_message (Too_many_fields { max_fields }) =
  Printf.sprintf "more than %d fields" max_fields

let default_max_fields = 1000

let decode encoded =
  let length = String.length encoded in
  let bytes = Buffer.create length in
  let rec from i =
    if i < length then
      match encoded.[i], Octets.escaped_byte encoded i with
      | _, Some byte -> Buffer.add_char bytes byte; from (i + 3)
      | '+', None -> Buffer.add_char bytes ' '; from (i + 1)
      | c, None -> Buffer.add_char bytes c; from (i + 1)
  in
  from 0;
  Octets.to_utf_8 (Buffer.contents bytes)

let pair field =
  match String.index_opt field '=' with
  | None -> (decode field, "")
  | Some i ->
    ( decode (String.sub field 0 i),
      decode (String.sub field (i + 1) (String.length field - i - 1)) )

let fields text =
  let length = String.length text in
  let rec from start () =
    if start >= length then Seq.Nil
    else
      let stop = Option.value (String.index_from_opt text start '&') ~default:length in
      if stop = start then from (stop + 1) ()
      else Seq.Cons (pair (String.sub text start (stop - start)), from (stop + 1))
  in
  from 0

let parse ?(max_fields = default_max_fields) text =
  let rec collect count pairs rest =
    match rest () with
    | Seq.Nil -> Ok (List.rev pairs)
    | Seq.Cons _ when count >= max_fields -> Error (Too_many_fields { max_fields })
    | Seq.Cons (pair, rest) -> collect (count + 1) (pair :: pairs) rest
  in
  collect 0 [] (fields text)

(* https://url.spec.whatwg.org/#urlencoded-serializing *)
let encode pairs =
  let text = Buffer.create 64 in
  let add part =
    String.iter
      (function
        | ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '*' | '+' | '-' | '.' | '_') as c ->
          Buffer.add_char text c
        | ' ' -> Buffer.add_char text '+'
        | c -> Printf.bprintf text "%%%02X" (Char.code c))
      part
  in
  List.iteri
    (fun i (name, value) ->
      if i > 0 then Buffer.add_char text '&';
      add name;
      Buffer.add_char text '=';
      add value)
    pairs;
  Buffer.contents text
