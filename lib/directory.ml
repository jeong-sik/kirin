(* No URL can name a file whose name is not UTF-8. *)
let is_shown ~hidden part =
  part <> "" && String.is_valid_utf_8 part && (part.[0] <> '.' || List.mem part hidden)

(* What [path] leads to. A link can lead anywhere, so what counts is where the
   path ends after all links are followed. *)
let resolve ~root path =
  Disk.if_there @@ fun () ->
  let real = Unix.realpath path in
  if real = root || String.starts_with ~prefix:(Filename.concat root "") real then
    Some { Disk.path = real; stats = Unix.stat real }
  else None

let find ~hidden dir name =
  if not (List.for_all (is_shown ~hidden) (String.split_on_char '/' name)) then None
  else
    let path = Filename.concat dir name in
    Disk.reading path @@ fun () ->
    match Disk.if_there (fun () -> resolve ~root:dir path) with
    | Some file when file.Disk.stats.st_kind = Unix.S_REG -> Some file
    | Some _ | None -> None

let entries path =
  let handle = Unix.opendir path in
  Fun.protect ~finally:(fun () -> Unix.closedir handle) @@ fun () ->
  let rec read names =
    match Unix.readdir handle with
    | name -> read (name :: names)
    | exception End_of_file -> List.sort String.compare names
  in
  read []

(* [above] are the directories that lead here. *)
let rec below ~hidden ~root ~above ~prefix (directory : Disk.file) =
  let identity = directory.stats.st_dev, directory.stats.st_ino in
  if List.mem identity above then []
  else
    entries directory.path
    |> List.filter (is_shown ~hidden)
    |> List.concat_map (fun entry ->
         let name = prefix ^ entry in
         match resolve ~root (Filename.concat directory.path entry) with
         | None -> []
         | Some found -> (
             match found.Disk.stats.st_kind with
             | S_REG -> [ name, found ]
             | S_DIR ->
               below ~hidden ~root ~above:(identity :: above) ~prefix:(name ^ "/") found
             | S_CHR | S_BLK | S_LNK | S_FIFO | S_SOCK -> []))

let list ~hidden dir =
  Disk.reading dir @@ fun () ->
  match Disk.if_there (fun () -> Some (Unix.realpath dir)) with
  | None -> []
  | Some root ->
  below ~hidden ~root ~above:[] ~prefix:"" { path = root; stats = Unix.stat root }
