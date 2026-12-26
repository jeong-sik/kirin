(* Reads the bytes a server sent as its client does. *)

(* The body of a response, by how the client found its end (RFC 9112 §6.3). *)
type body =
  | No_body  (* an answer to HEAD, or a 1xx, 204 or 304 *)
  | Sized of string
  | Chunked of string
  | Until_close of string

type response = { status : int; headers : (string * string) list; body : body }

let header name r = List.assoc_opt name r.headers
let body r = match r.body with No_body -> "" | Sized s | Chunked s | Until_close s -> s

let find_from s needle from =
  let n = String.length needle in
  let rec at i =
    if i + n > String.length s then None
    else if String.sub s i n = needle then Some i
    else at (i + 1)
  in
  at from

let contains s needle = Option.is_some (find_from s needle 0)

(* The payload of a chunked body that starts at [pos], and the position after
   its last chunk; an [Error] says what is missing. *)
let dechunk out pos =
  let buf = Buffer.create 64 in
  let rec chunk pos =
    match find_from out "\r\n" pos with
    | None -> Error "the chunked body ends without its last chunk"
    | Some line_end -> (
      let data = line_end + 2 in
      match int_of_string_opt ("0x" ^ String.sub out pos (line_end - pos)) with
      | None -> Error "bad chunk size"
      | Some 0 when data + 2 <= String.length out -> Ok (Buffer.contents buf, data + 2)
      | Some n when n > 0 && data + n + 2 <= String.length out ->
        Buffer.add_substring buf out data n;
        chunk (data + n + 2)
      | Some _ -> Error "the chunked body ends inside a chunk")
  in
  chunk pos

let parse_head head =
  match String.split_on_char '\n' head |> List.map String.trim with
  | [] -> Error "no status line"
  | status_line :: lines -> (
    let field line =
      Option.map
        (fun i ->
          ( String.lowercase_ascii (String.sub line 0 i),
            String.trim (String.sub line (i + 1) (String.length line - i - 1)) ))
        (String.index_opt line ':')
    in
    match String.split_on_char ' ' status_line with
    | "HTTP/1.1" :: code :: _ when Option.is_some (int_of_string_opt code) ->
      Ok (int_of_string code, List.filter_map field lines)
    | _ -> Error (Printf.sprintf "bad status line %S" status_line))

(* The responses in [out], one after another, as a client splits them that
   sent requests with the methods [meths], in order; a request past the end
   of [meths] is a GET. [Error] when a response is cut short or its framing
   is contradictory, with the responses before it. *)
let parse_responses ?(meths = []) out =
  let rec go pos meths acc =
    if pos >= String.length out then Ok (List.rev acc)
    else
      let fail why = Error (List.rev acc, why) in
      match find_from out "\r\n\r\n" pos with
      | None -> fail (Printf.sprintf "no end of headers in %S" (String.sub out pos (String.length out - pos)))
      | Some head_end -> (
        let start = head_end + 4 in
        match parse_head (String.sub out pos (head_end - pos)) with
        | Error why -> fail why
        | Ok (status, headers) -> (
          let next_meths = match meths with [] -> [] | _ :: rest -> rest in
          let continue body next = go next next_meths ({ status; headers; body } :: acc) in
          let is_head = match meths with "HEAD" :: _ -> true | _ -> false in
          let fields name = List.filter (fun (n, _) -> n = name) headers |> List.map snd in
          if is_head || status < 200 || status = 204 || status = 304 then continue No_body start
          else
            match fields "transfer-encoding", fields "content-length" with
            | [ "chunked" ], [] -> (
              match dechunk out start with
              | Ok (body, next) -> continue (Chunked body) next
              | Error why -> fail why)
            | [], [ length ] -> (
              match int_of_string_opt length with
              | Some n when start + n <= String.length out ->
                continue (Sized (String.sub out start n)) (start + n)
              | Some n ->
                fail
                  (Printf.sprintf "%d of %d bytes of the body arrived"
                     (String.length out - start) n)
              | None -> fail (Printf.sprintf "bad Content-Length %S" length))
            | [], [] ->
              continue
                (Until_close (String.sub out start (String.length out - start)))
                (String.length out)
            | tes, lengths ->
              fail
                (Printf.sprintf "contradictory framing: Transfer-Encoding [%s], Content-Length [%s]"
                   (String.concat "; " tes) (String.concat "; " lengths))))
  in
  go 0 meths []

(* As [parse_responses], failing the test when [out] is not a sequence of
   whole responses. *)
let responses ?meths out =
  match parse_responses ?meths out with
  | Ok rs -> rs
  | Error (whole, why) ->
    Alcotest.failf "after %d whole responses: %s" (List.length whole) why

let only_response ?meths out =
  match responses ?meths out with
  | [ r ] -> r
  | rs -> Alcotest.failf "expected one response, got %d" (List.length rs)

(* What a client makes of a body with [Content-Encoding: gzip]. *)
let gunzip compressed =
  let taken = ref 0 in
  let refill input =
    let len = min (String.length compressed - !taken) De.io_buffer_size in
    Bigstringaf.blit_from_string compressed ~src_off:!taken input ~dst_off:0 ~len;
    taken := !taken + len;
    len
  in
  let plain = Buffer.create (4 * String.length compressed) in
  let flush output len = Buffer.add_string plain (Bigstringaf.substring output ~off:0 ~len) in
  let buffer () = De.bigstring_create De.io_buffer_size in
  match Gz.Higher.uncompress ~refill ~flush (buffer ()) (buffer ()) with
  | Ok _ -> Buffer.contents plain
  | Error (`Msg why) -> Alcotest.failf "gunzip: %s" why
