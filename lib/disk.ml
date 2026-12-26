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

let read_part ~may_grow { path; stats } (part : Byte_range.part) take =
  let changed () = raise (Unreadable { path; reason = "the file has changed" }) in
  let fd = reading path (fun () -> Unix.openfile path [ O_RDONLY; O_CLOEXEC ] 0) in
  (* Without a thread, because a fiber that is cancelled gets none. *)
  Fun.protect ~finally:(fun () -> Unix.close fd) @@ fun () ->
  reading path (fun () ->
    if not (is_same ~may_grow stats (Unix.fstat fd)) then changed ();
    ignore (Unix.lseek fd part.first SEEK_SET));
  let rec from left =
    if left > 0 then begin
      let block = Bytes.create (min left block_size) in
      match reading path (fun () -> Unix.read fd block 0 (Bytes.length block)) with
      | 0 -> changed ()
      | n ->
        take (Bytes.sub_string block 0 n);
        from (left - n)
    end
  in
  from part.length

let content ~may_grow file =
  let part (part : Byte_range.part) =
    Response.Stream
      {
        length = Some part.length;
        write = (fun body -> read_part ~may_grow file part body.send);
      }
  in
  Representation.Anywhere { length = file.stats.st_size; part }

let read file take =
  read_part ~may_grow:false file { first = 0; length = file.stats.st_size } take
