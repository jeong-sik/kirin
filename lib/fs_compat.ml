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
      match eio Eio.Path.(fs / path) with
      | result -> result
      | exception Eio.Io (error, _) -> fail path (reason error)
      (* No event loop runs here, for example because the server has ended. *)
      | exception Effect.Unhandled _ -> blocking path)

(* What an open channel cannot do, it says without the name of its file. *)
let naming path f = try f () with Sys_error reason -> fail path reason

let load path =
  with_file path
    (* Not [Eio.Path.load]: it reads as much as the size of the file says, which is 0 for
       the files in [/proc]. *)
    ~eio:(fun file -> Eio.Path.with_open_in file Eio.Flow.read_all)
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

let permissions_of_directory = 0o755
let permissions_of_file = 0o644

let rec mkdir_p path =
  if not (is_directory path) then begin
    let above = Filename.dirname path in
    if above <> path then mkdir_p above;
    try Unix.mkdir path permissions_of_directory with
    (* Somebody else was faster. *)
    | Unix.Unix_error (EEXIST, _, _) when is_directory path -> ()
    | Unix.Unix_error (error, _, _) -> fail path (Unix.error_message error)
  end

(* Straight into what is at [path]. *)
let write_into flags path content =
  Out_channel.with_open_gen (Open_wronly :: Open_creat :: flags) permissions_of_file path
    (fun channel ->
      naming path (fun () ->
        Out_channel.output_string channel content;
        (* The end of [with_open_gen] ignores what could not be written. *)
        Out_channel.flush channel))

(* Into a new file, which takes the place of the one at [path] when it is complete. *)
let write_over ?permissions path content =
  let directory = Filename.dirname path in
  Unix.access directory [ W_OK; X_OK ];
  let draft, channel =
    (* [Static] does not show a name that starts with a dot. *)
    Filename.open_temp_file ~mode:[ Open_binary ] ~temp_dir:directory ".kirin-" ""
      ~perms:(Option.value permissions ~default:permissions_of_file)
  in
  try
    (* The system has taken away what the umask of this program does not allow. *)
    Option.iter (Unix.fchmod (Unix.descr_of_out_channel channel)) permissions;
    naming path (fun () ->
      Out_channel.output_string channel content;
      Out_channel.close channel;
      Sys.rename draft path)
  with error ->
    Out_channel.close_noerr channel;
    (try Sys.remove draft with Sys_error _ -> ());
    raise error

(* Where a link leads to, also if there is nothing yet. *)
let rec end_of_links path =
  match Unix.readlink path with
  | exception Unix.Unix_error ((EINVAL | ENOENT), _, _) -> path
  | target when Filename.is_relative target ->
    end_of_links (Filename.concat (Filename.dirname path) target)
  | target -> end_of_links target

let replace path content =
  match Unix.stat path with
  | { st_kind = S_REG; st_perm; _ } ->
    (* A file that this program may not change stays as it is. *)
    Unix.access path [ W_OK ];
    write_over ~permissions:st_perm (end_of_links path) content
  | exception Unix.Unix_error (ENOENT, _, _) -> write_over (end_of_links path) content
  | { st_kind = S_DIR | S_CHR | S_BLK | S_LNK | S_FIFO | S_SOCK; _ } ->
    write_into [ Open_trunc ] path content

let save ?(append = false) path content =
  mkdir_p (Filename.dirname path);
  let write () =
    if append then write_into [ Open_append ] path content else replace path content
  in
  try With_or_without_eio.in_thread write
  with Unix.Unix_error (error, _, named) ->
    fail (if named = "" then path else named) (Unix.error_message error)
