let file_system : Eio.Fs.dir_ty Eio.Path.t option Atomic.t = Atomic.make None
let set_fs fs = Atomic.set file_system (Some fs)
let fail path reason = raise (Sys_error (path ^ ": " ^ reason))

(* What the operating system said, without what Eio puts around it. *)
let reason (error : Eio.Exn.err) =
  let of_system : Eio.Exn.Backend.t -> string option = function
    | Eio_unix.Unix_error (error, _, _) -> Some (Unix.error_message error)
    | _ -> None
  in
  let said =
    match error with
    | Eio.Fs.E (Already_exists error | Not_found error | Permission_denied error)
    | Eio.Exn.X error -> of_system error
    | _ -> None
  in
  match said with
  | Some text -> text
  | None -> Format.asprintf "%a" Eio.Exn.pp_err error

let with_file path ~eio ~blocking =
  match Atomic.get file_system with
  | None -> blocking path
  | Some fs -> (
      try eio Eio.Path.(fs / path) with Eio.Io (error, _) -> fail path (reason error))

(* What an open channel cannot do, it says without the name of its file. *)
let naming path f = try f () with Sys_error reason -> fail path reason

let load path =
  with_file path
    ~eio:(fun file -> Eio.Path.load file)
    ~blocking:(fun path ->
      In_channel.with_open_bin path (fun channel ->
        naming path (fun () -> In_channel.input_all channel)))

let load_binary = load

let file_exists path =
  with_file path ~blocking:Sys.file_exists ~eio:(fun file ->
    match Eio.Path.kind ~follow:true file with
    | `Not_found -> false
    | _ -> true
    | exception Eio.Io _ -> false)

let is_directory path =
  with_file path
    ~blocking:(fun path -> try Sys.is_directory path with Sys_error _ -> false)
    ~eio:(fun file ->
      match Eio.Path.kind ~follow:true file with
      | `Directory -> true
      | _ -> false
      | exception Eio.Io _ -> false)

let readdir path =
  with_file path
    ~eio:(fun directory -> Eio.Path.read_dir directory)
    ~blocking:(fun path -> List.sort String.compare (Array.to_list (Sys.readdir path)))

let rec mkdir_p path =
  if not (is_directory path) then begin
    let above = Filename.dirname path in
    if above <> path then mkdir_p above;
    try Unix.mkdir path 0o755 with
    (* Somebody else was faster. *)
    | Unix.Unix_error (EEXIST, _, _) when is_directory path -> ()
    | Unix.Unix_error (error, _, _) -> fail path (Unix.error_message error)
  end

let save ?(append = false) path content =
  let permissions = 0o644 in
  mkdir_p (Filename.dirname path);
  with_file path
    ~eio:(fun file ->
      (* Eio truncates first and appends then, if it is told to do both. *)
      let create = if append then `If_missing permissions else `Or_truncate permissions in
      Eio.Path.save ~append ~create file content)
    ~blocking:(fun path ->
      let flags = [ Open_wronly; Open_creat; (if append then Open_append else Open_trunc) ] in
      Out_channel.with_open_gen flags permissions path (fun channel ->
        naming path (fun () ->
          Out_channel.output_string channel content;
          (* The end of [with_open_gen] ignores what could not be written. *)
          Out_channel.flush channel)))
