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

let parse ?(max_fields = default_max_fields) text =
  let length = String.length text in
  let rec from start count pairs =
    if start >= length then Ok (List.rev pairs)
    else
      let stop = Option.value (String.index_from_opt text start '&') ~default:length in
      if stop = start then from (stop + 1) count pairs
      else if count >= max_fields then Error (Too_many_fields { max_fields })
      else
        from (stop + 1) (count + 1) (pair (String.sub text start (stop - start)) :: pairs)
  in
  from 0 0 []
