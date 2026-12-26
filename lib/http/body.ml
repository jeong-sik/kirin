type error =
  | Too_large of { limit : int }
  | Cut_short
  | Bad_chunk
  | Timed_out

exception Failed of error

let pp_error ppf = function
  | Too_large { limit } -> Format.fprintf ppf "the body is longer than %d bytes" limit
  | Cut_short -> Format.pp_print_string ppf "the connection ended inside the body"
  | Bad_chunk -> Format.pp_print_string ppf "malformed chunked body"
  | Timed_out -> Format.pp_print_string ppf "the client stopped sending the body"

let () =
  Printexc.register_printer (function
    | Failed e -> Some (Format.asprintf "Kirin_http.Body.Failed (%a)" pp_error e)
    | _ -> None)

let error_status : error -> Http.Status.t = function
  | Too_large _ -> `Request_entity_too_large
  | Cut_short | Bad_chunk -> `Bad_request
  | Timed_out -> `Request_timeout

let fail e = raise (Failed e)

type decoder = { view : limit:int -> Cstruct.t; consume : int -> unit }

let wait ensure n = try ensure n with End_of_file -> fail Cut_short

(* What [r] holds, up to [most] bytes. *)
let peek_up_to r most =
  let data = Input.peek r in
  Cstruct.sub data 0 (min most (Cstruct.length data))

let sized r ~ensure length =
  let left = ref length in
  let view ~limit =
    if length > limit then fail (Too_large { limit });
    if !left = 0 then Cstruct.empty
    else begin
      wait ensure 1;
      peek_up_to r !left
    end
  in
  let consume n =
    Input.consume r n;
    left := !left - n
  in
  { view; consume }

(* RFC 9112 §7.1. *)
type chunks =
  | Size_line  (* the next bytes are the size of a chunk *)
  | Data of int  (* that many bytes of the chunk are left *)
  | Data_end  (* the next bytes are the line end after the data *)
  | Trailers
  | Finished

let max_chunk_extras = 16 * 1024

(* The size at the start of a chunk's line, and the number of its digits. *)
let chunk_size ~limit line =
  let digit = function
    | '0' .. '9' as c -> Some (Char.code c - Char.code '0')
    | 'a' .. 'f' as c -> Some (Char.code c - Char.code 'a' + 10)
    | 'A' .. 'F' as c -> Some (Char.code c - Char.code 'A' + 10)
    | _ -> None
  in
  let rec go i size =
    match if i < String.length line then digit line.[i] else None with
    | Some d when size > (max_int - d) / 16 -> fail (Too_large { limit })
    | Some d -> go (i + 1) ((size * 16) + d)
    | None -> size, i
  in
  match go 0 0 with
  | _, 0 -> fail Bad_chunk
  | size_and_digits -> size_and_digits

(* [chunk-ext] starts with a semicolon, after optional blanks. Extensions are
   ignored, but not a character that another program could take for the end of
   the line. *)
let check_extension line start =
  let extension = String.sub line start (String.length line - start) in
  let is_extension =
    match String.trim extension with
    | "" -> extension = ""
    | s -> s.[0] = ';' && String.for_all Field.is_value_char extension
  in
  if not is_extension then fail Bad_chunk

let chunked r ~ensure =
  let state = ref Size_line in
  let received = ref 0 in
  let extras = ref 0 in
  (* The next line, without its end. *)
  let line () =
    let rec find from =
      let data = Input.peek r in
      match Bigstringaf.memchr data.buffer (data.off + from) '\n' (data.len - from) with
      | -1 ->
        let received = Cstruct.length data in
        (try wait ensure (received + 1)
         with Input.Full -> fail Bad_chunk);
        find received
      | at -> at - data.off
    in
    let line_feed = find 0 in
    let data = Input.peek r in
    if line_feed = 0 || Cstruct.get_char data (line_feed - 1) <> '\r' then fail Bad_chunk;
    let line = Cstruct.to_string ~len:(line_feed - 1) data in
    Input.consume r (line_feed + 1);
    line
  in
  let spend n =
    extras := !extras + n;
    if !extras > max_chunk_extras + !received then fail Bad_chunk
  in
  let rec trailers () =
    match line () with
    | "" -> ()
    | s ->
      spend (String.length s);
      if Option.is_none (Field.parse s ~start:0 ~stop:(String.length s)) then fail Bad_chunk;
      trailers ()
  in
  let rec view ~limit =
    match !state with
    | Finished -> Cstruct.empty
    | Data left ->
      wait ensure 1;
      peek_up_to r left
    | Data_end ->
      if line () <> "" then fail Bad_chunk;
      state := Size_line;
      view ~limit
    | Size_line ->
      let line = line () in
      let size, digits = chunk_size ~limit line in
      check_extension line digits;
      spend (String.length line - digits);
      if size > limit - !received then fail (Too_large { limit });
      received := !received + size;
      state := if size = 0 then Trailers else Data size;
      view ~limit
    | Trailers ->
      trailers ();
      state := Finished;
      Cstruct.empty
  in
  let consume n =
    match !state with
    | Data left ->
      Input.consume r n;
      state := if n = left then Data_end else Data (left - n)
    | Size_line | Data_end | Trailers | Finished ->
      if n > 0 then invalid_arg "Body: consumed more than was shown"
  in
  { view; consume }

let ends_with_connection r ~ensure =
  let received = ref 0 in
  let view ~limit =
    match ensure 1 with
    | () ->
      let data = Input.peek r in
      if Cstruct.length data > limit - !received then fail (Too_large { limit });
      data
    | exception End_of_file -> Cstruct.empty
  in
  let consume n =
    Input.consume r n;
    received := !received + n
  in
  { view; consume }

type progress = Open | Ended | Broken of error

type t = {
  decoder : decoder;
  length : int option;
  mutable limit : int;
  mutable progress : progress;
  mutable taken : int;  (* bytes taken off the connection *)
  mutable kept : Bytes.t;  (* the first [kept_length] of them, for [to_string] *)
  mutable kept_length : int;
  (* Fibers of one handler may read at the same time, and a read waits. *)
  lock : Eio.Mutex.t;
  domain : Domain.id;  (* of the connection *)
}

let nothing = { view = (fun ~limit:_ -> Cstruct.empty); consume = ignore }

let of_string s =
  let length = String.length s in
  {
    decoder = nothing;
    length = Some length;
    limit = max_int;
    progress = Ended;
    taken = length;
    (* Never written to: the body has ended. *)
    kept = Bytes.unsafe_of_string s;
    kept_length = length;
    lock = Eio.Mutex.create ();
    domain = Domain.self ();
  }

let read_by decoder ~length ~limit =
  {
    decoder;
    length;
    limit;
    progress = (if length = Some 0 then Ended else Open);
    taken = 0;
    kept = Bytes.empty;
    kept_length = 0;
    lock = Eio.Mutex.create ();
    domain = Domain.self ();
  }

let of_connection r framing ~ensure ~limit =
  match (framing : Framing.t) with
  | Length n -> read_by (sized r ~ensure n) ~length:(Some n) ~limit
  | Chunked -> read_by (chunked r ~ensure) ~length:None ~limit

let until_end r ~ensure ~limit = read_by (ends_with_connection r ~ensure) ~length:None ~limit

let length t = t.length
let limit t = t.limit
let set_limit t n = t.limit <- n

(* The next bytes of an open body; at its end, empty. *)
let view t =
  (* With HTTP/2, to read is also to write: it opens the window for more. *)
  if Domain.self () <> t.domain then
    invalid_arg "Kirin_http.Body: a body is read in another domain than that of its connection";
  match t.decoder.view ~limit:t.limit with
  | data ->
    if Cstruct.length data = 0 then t.progress <- Ended;
    data
  | exception (Failed e as exn) ->
    t.progress <- Broken e;
    raise exn

let consume t n =
  t.decoder.consume n;
  t.taken <- t.taken + n

let first_kept_size = 4096

(* The client can announce any length: memory follows what has arrived. *)
let keep t data =
  let n = Cstruct.length data in
  let needed = t.kept_length + n in
  if needed > Bytes.length t.kept then begin
    let doubled = max needed (max first_kept_size (2 * Bytes.length t.kept)) in
    let size = match t.length with Some length -> min length doubled | None -> doubled in
    let grown = Bytes.create size in
    Bytes.blit t.kept 0 grown 0 t.kept_length;
    t.kept <- grown
  end;
  Cstruct.blit_to_bytes data 0 t.kept t.kept_length n;
  t.kept_length <- needed

let rec keep_all t =
  match t.progress with
  | Broken e -> fail e
  | Ended ->
    if Bytes.length t.kept > t.kept_length then t.kept <- Bytes.sub t.kept 0 t.kept_length
  | Open ->
    let data = view t in
    keep t data;
    consume t (Cstruct.length data);
    keep_all t

let to_string t =
  Eio.Mutex.use_ro t.lock (fun () ->
    (match t.progress with
     | Broken e -> fail e
     | Open | Ended ->
       if t.kept_length < t.taken then
         invalid_arg "Kirin_http.Body.to_string: a part of the body was read through a source");
    keep_all t;
    (* Nothing writes to [kept] once the body has ended. *)
    Bytes.unsafe_to_string t.kept)

let to_result t =
  match to_string t with
  | s -> Ok s
  | exception Failed e -> Error e

module Source = struct
  type nonrec t = { body : t; mutable position : int }

  let read_methods = []

  let single_read { body; position } dst =
    if position < body.kept_length then begin
      let n = min (Cstruct.length dst) (body.kept_length - position) in
      Cstruct.blit_from_bytes body.kept position dst 0 n;
      n
    end
    else if position < body.taken then
      invalid_arg "Kirin_http.Body.source: another source took these bytes"
    else
      match body.progress with
      | Broken e -> fail e
      | Ended -> raise End_of_file
      | Open -> (
          let data = view body in
          match min (Cstruct.length dst) (Cstruct.length data) with
          | 0 when Cstruct.length data = 0 -> raise End_of_file
          | n ->
            Cstruct.blit data 0 dst 0 n;
            consume body n;
            n)

  let single_read t dst =
    Eio.Mutex.use_ro t.body.lock (fun () ->
      let n = single_read t dst in
      t.position <- t.position + n;
      n)
end

let source =
  let ops = Eio.Flow.Pi.source (module Source) in
  fun body -> Eio.Resource.T ({ Source.body; position = 0 }, ops)

let left t =
  match t.progress with
  | Ended -> Some 0
  | Open | Broken _ -> Option.map (fun length -> length - t.taken) t.length

let discard t ~at_most =
  let too_long = match left t with Some n -> n > at_most | None -> false in
  let rec go allowed =
    match t.progress with
    | Ended -> true
    | Broken _ -> false
    | Open ->
      let n = Cstruct.length (view t) in
      n <= allowed
      && begin
        consume t n;
        go (allowed - n)
      end
  in
  (not too_long)
  && Eio.Mutex.use_ro t.lock (fun () -> try go at_most with Failed _ -> false)
