(** Fs_compat - Eio-native file I/O with blocking fallback

    This module provides Eio-native file operations when the global fs path
    is set, falling back to blocking Unix I/O when not available (e.g., in tests).

    Usage:
    1. At application startup (in Eio_main.run):
       {[
         Fs_compat.set_fs (Eio.Stdenv.fs env)
       ]}

    2. Throughout the codebase:
       {[
         let content = Fs_compat.load "config.json" in
         Fs_compat.save "output.txt" content
       ]}
*)

(** Global filesystem path - set once at startup *)
let global_fs : Eio.Fs.dir_ty Eio.Path.t option ref = ref None

(** Set the global filesystem path. Call once at startup. *)
let set_fs fs = global_fs := Some fs

(** Get the current filesystem path, if set *)
let get_fs () = !global_fs

(** mkdir -p for paths on the host filesystem.

    We intentionally avoid shelling out to `mkdir -p` to prevent command
    injection and to keep behavior consistent across Eio/non-Eio call sites. *)
let mkdir_p path =
  let rec go p =
    if p = "." || p = "/" then ()
    else if Sys.file_exists p then (
      if Sys.is_directory p then ()
      else invalid_arg (Printf.sprintf "Fs_compat.mkdir_p: %S exists and is not a directory" p))
    else (
      go (Filename.dirname p);
      try Unix.mkdir p 0o755 with
      | Unix.Unix_error (Unix.EEXIST, _, _) -> ())
  in
  go path

(** Load entire file contents as string.
    Uses Eio.Path.load when fs is set, falls back to In_channel. *)
let load path =
  match !global_fs with
  | Some fs ->
    let p = Eio.Path.(fs / path) in
    Eio.Path.load p
  | None ->
    In_channel.(with_open_text path input_all)

(** Load entire file contents as bytes (binary mode).
    Uses Eio.Path.load when fs is set, falls back to In_channel. *)
let load_binary path =
  match !global_fs with
  | Some fs ->
    let p = Eio.Path.(fs / path) in
    Eio.Path.load p
  | None ->
    In_channel.(with_open_bin path input_all)

(** Save string content to file (creates parent dirs if needed).
    Uses Eio.Path.save when fs is set, falls back to Out_channel. *)
let save ?(append=false) path content =
  let dir = Filename.dirname path in
  if dir <> "." then mkdir_p dir;
  match !global_fs with
  | Some fs ->
    let p = Eio.Path.(fs / path) in
    (* Eio truncates first and appends then, if it is told to do both. *)
    let create = if append then `If_missing 0o644 else `Or_truncate 0o644 in
    Eio.Path.save ~append ~create p content
  | None ->
    let flags = if append then [Open_append; Open_creat] else [Open_wronly; Open_creat; Open_trunc] in
    Out_channel.(with_open_gen flags 0o644 path (fun oc -> output_string oc content))

(** Check if a file exists.
    Uses Eio.Path when fs is set, falls back to Sys.file_exists. *)
let file_exists path =
  match !global_fs with
  | Some fs ->
    let p = Eio.Path.(fs / path) in
    (match Eio.Path.kind ~follow:true p with
     | `Regular_file | `Directory -> true
     | _ -> false
     | exception Eio.Io _ -> false)
  | None ->
    Sys.file_exists path

(** Check if path is a directory.
    Uses Eio.Path when fs is set, falls back to Sys.is_directory. *)
let is_directory path =
  match !global_fs with
  | Some fs ->
    let p = Eio.Path.(fs / path) in
    (match Eio.Path.kind ~follow:true p with
     | `Directory -> true
     | _ -> false
     | exception Eio.Io _ -> false)
  | None ->
    Sys.is_directory path

(** Size in bytes of the regular file at [path], following symlinks. [None]
    when there is none, also because [path] goes through something that is not
    a directory or holds a name no file can have.
    Uses Eio.Path when fs is set, falls back to Unix.stat. *)
let regular_file_size path =
  match !global_fs with
  | Some fs ->
    (match Eio.Path.stat ~follow:true Eio.Path.(fs / path) with
     | { kind = `Regular_file; size; _ } -> Some (Optint.Int63.to_int size)
     | { kind = `Unknown | `Fifo | `Character_special | `Directory | `Block_device
              | `Symbolic_link | `Socket; _ } -> None
     | exception
         Eio.Io
           ( ( Eio.Fs.E (Eio.Fs.Not_found _)
             | Eio.Exn.X (Eio_unix.Unix_error ((ENOTDIR | ENAMETOOLONG), _, _)) ),
             _ ) ->
       None)
  | None ->
    (match Unix.LargeFile.stat path with
     | { st_kind = S_REG; st_size; _ } -> Some (Int64.to_int st_size)
     | { st_kind = S_DIR | S_CHR | S_BLK | S_LNK | S_FIFO | S_SOCK; _ } -> None
     | exception Unix.Unix_error ((ENOENT | ENOTDIR | ENAMETOOLONG), _, _) -> None)

(** List directory contents.
    Uses Eio.Path when fs is set, falls back to Sys.readdir. *)
let readdir path =
  match !global_fs with
  | Some fs ->
    let p = Eio.Path.(fs / path) in
    Eio.Path.read_dir p
  | None ->
    Array.to_list (Sys.readdir path)
