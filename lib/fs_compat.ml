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
      )

(* What an open channel cannot do, it says without the name of its file. *)
let naming path f = try f () with Sys_error reason -> fail path reason

let load path =
  with_file path
    (* Not [Eio.Path.load]: before Eio 1.6 it reads as much as the size of the file says,
       which is 0 for the files in [/proc]. *)
    ~eio:(fun file ->
      Eio.Path.with_open_in file (fun flow ->
        let content = Cstruct.create (Optint.Int63.to_int (Eio.File.size flow)) in
        Eio.Flow.read_exact flow content;
        Cstruct.to_string content))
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

(* [f fd], and then [fd] is closed. A disk in the network may only say at the end that it has no
   room, so what [Unix.close] raises counts too, unless [f] has failed before. *)
let closing fd f =
  match f fd with
  | () -> Unix.close fd
  | exception error ->
    (try Unix.close fd with Unix.Unix_error _ -> ());
    raise error

let write content fd =
  ignore (Unix.write_substring fd content 0 (String.length content) : int)

let new_files = Atomic.make 0

(* An empty file in [directory], with a name that no other one has. *)
let rec new_file directory ~permissions =
  (* [Static] does not show a name that starts with a dot. *)
  let name = Printf.sprintf ".kirin-%d-%d" (Unix.getpid ()) (Atomic.fetch_and_add new_files 1) in
  let path = Filename.concat directory name in
  match Unix.openfile path [ O_WRONLY; O_CREAT; O_EXCL; O_CLOEXEC ] permissions with
  | fd -> path, fd
  (* A process that was killed has left it behind. *)
  | exception Unix.Unix_error (EEXIST, _, _) -> new_file directory ~permissions
  | exception Unix.Unix_error (error, _, _) -> fail directory (Unix.error_message error)

(* Who could open [old] can open [fd] too, as far as the system allows it: only root may give a
   file to another user, and everybody else only to a group of their own. *)
let same_access (old : Unix.stats) fd =
  let give user group =
    try Unix.fchown fd user group with Unix.Unix_error _ -> ()
  in
  let as_it_is = -1 in
  give as_it_is old.st_gid;
  give old.st_uid as_it_is;
  Unix.fchmod fd old.st_perm

(* A new file takes the place of the one at [path] when it is complete. *)
let write_over ?old path content =
  (* Nobody else can open it before it has the right group. *)
  let permissions = if Option.is_some old then 0o600 else permissions_of_file in
  let draft, fd = new_file (Filename.dirname path) ~permissions in
  try
    closing fd (fun fd ->
      Option.iter (fun old -> same_access old fd) old;
      write content fd);
    Unix.rename draft path
  with error ->
    (try Unix.unlink draft with Unix.Unix_error _ -> ());
    raise error

let write_into flags path content =
  closing
    (Unix.openfile path (O_WRONLY :: O_CREAT :: O_CLOEXEC :: flags) permissions_of_file)
    (write content)

(* Where a link leads to, also if there is nothing yet. *)
let rec end_of_links path =
  match Unix.readlink path with
  | exception Unix.Unix_error ((EINVAL | ENOENT), _, _) -> path
  | target when Filename.is_relative target ->
    end_of_links (Filename.concat (Filename.dirname path) target)
  | target -> end_of_links target

let replace path content =
  match Unix.stat path with
  | { st_kind = S_REG; _ } as old ->
    (* Who may not write into a file must not replace it either. *)
    Unix.close (Unix.openfile path [ O_WRONLY; O_CLOEXEC ] 0);
    ignore (old : Unix.stats);
    write_into [ O_TRUNC ] path content
  | exception Unix.Unix_error (ENOENT, _, _) -> write_over (end_of_links path) content
  | { st_kind = S_DIR | S_CHR | S_BLK | S_LNK | S_FIFO | S_SOCK; _ } ->
    write_into [ O_TRUNC ] path content

let save ?(append = false) path content =
  mkdir_p (Filename.dirname path);
  let write () =
    if append then write_into [ O_APPEND ] path content else replace path content
  in
  try With_or_without_eio.in_thread write
  with Unix.Unix_error (error, _, _) -> fail path (Unix.error_message error)
