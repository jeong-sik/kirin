type file = { path : string; stats : Unix.stats }

exception Unreadable of { path : string; reason : string }

let reading path f =
  try With_or_without_eio.in_thread f
  with Unix.Unix_error (error, _, named) ->
    raise
      (Unreadable
         { path = (if named = "" then path else named); reason = Unix.error_message error })

let if_there f =
  try f () with Unix.Unix_error ((ENOENT | ENOTDIR | ELOOP | ENAMETOOLONG), _, _) -> None

let find path =
  reading path @@ fun () ->
  if_there @@ fun () ->
  let stats = Unix.stat path in
  if stats.st_kind = Unix.S_REG then Some { path; stats } else None

let block_size = 64 * 1024

let is_same ~may_grow (before : Unix.stats) (now : Unix.stats) =
  before.st_dev = now.st_dev
  && before.st_ino = now.st_ino
  &&
  if may_grow then now.st_size >= before.st_size
  else now.st_size = before.st_size && now.st_mtime = before.st_mtime

let has_changed path = raise (Unreadable { path; reason = "the file has changed" })

type now = Whole of string | Larger of file | Gone

(* All of a small file, unless something else is at its path by now. *)
let whole { path; stats } =
  reading path @@ fun () ->
  if_there @@ fun () ->
  (* For a pipe, opening would wait without O_NONBLOCK. *)
  let fd = Unix.openfile path [ O_RDONLY; O_NONBLOCK; O_CLOEXEC ] 0 in
  Fun.protect ~finally:(fun () -> Unix.close fd) @@ fun () ->
  let content = Bytes.create stats.st_size in
  let rec is_filled_from at =
    match Unix.read fd content at (stats.st_size - at) with
    | 0 -> at = stats.st_size
    | n -> is_filled_from (at + n)
  in
  if is_same ~may_grow:true stats (Unix.fstat fd) && is_filled_from 0 then
    Some (Bytes.unsafe_to_string content)
  else None

let now look =
  let rec from ~look_again =
    match look () with
    | None -> Gone
    | Some file when file.stats.st_size > block_size -> Larger file
    | Some file -> (
        match whole file with
        | Some content -> Whole content
        | None -> if look_again then from ~look_again:false else has_changed file.path)
  in
  from ~look_again:true

let read_part ~may_grow { path; stats } (part : Byte_range.part) ~await_turn take =
  let fd = reading path (fun () -> Unix.openfile path [ O_RDONLY; O_CLOEXEC ] 0) in
  (* Without a thread, because a fiber that is cancelled gets none. *)
  Fun.protect ~finally:(fun () -> Unix.close fd) @@ fun () ->
  reading path (fun () ->
    if not (is_same ~may_grow stats (Unix.fstat fd)) then has_changed path;
    ignore (Unix.lseek fd part.first SEEK_SET));
  let rec from left =
    if left > 0 then begin
      await_turn ();
      let block = Bytes.create (min left block_size) in
      match reading path (fun () -> Unix.read fd block 0 (Bytes.length block)) with
      | 0 -> has_changed path
      | n ->
        let read = if n = Bytes.length block then block else Bytes.sub block 0 n in
        (* Nobody writes to it any more, so it needs no copy. *)
        take (Bytes.unsafe_to_string read);
        from (left - n)
    end
  in
  from part.length

let content ~may_grow file =
  let part (part : Byte_range.part) =
    Response.Stream
      {
        length = Some part.length;
        write = (fun { send; await_turn; _ } -> read_part ~may_grow file part ~await_turn send);
      }
  in
  Representation.Anywhere { length = file.stats.st_size; part }

let read file take =
  read_part ~may_grow:false file { first = 0; length = file.stats.st_size } ~await_turn:ignore take
