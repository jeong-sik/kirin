(* As it is, and with gzip when that is made and smaller. *)
type t = { plain : Representation.t; gzipped : Representation.t option }

let form ~content_type etag content : Representation.t =
  let headers =
    Http.Header.of_list
      [
        "content-type", content_type;
        (* Without it a browser may take a text of a user for a page or a script. *)
        "x-content-type-options", "nosniff";
        "etag", Etag.to_string etag;
        "accept-ranges", "bytes";
      ]
  in
  { etag = Some etag; last_modified = None; headers; content }

let in_memory text = Representation.content_of_body (String text)

let with_field name value (form : Representation.t) =
  { form with headers = Http.Header.add form.headers name value }

let with_cache policy file =
  let with_policy = with_field "cache-control" (Cache_control.to_string policy) in
  { plain = with_policy file.plain; gzipped = Option.map with_policy file.gzipped }

let answer req file =
  match file.gzipped with
  | Some gzipped when Compress.accepts req -> Representation.answer req gzipped
  | Some _ | None -> Representation.answer req file.plain

(* -- Files that change --------------------------------------------------------- *)

(* The size and the times of a file on this machine. The time of the last change
   to the content is not enough: many tools set it to a fixed one, so that two
   builds are the same. *)
let tag_of_stats (stats : Unix.stats) =
  Etag.generate
    (Printf.sprintf "%d %d %h %h" stats.st_ino stats.st_size stats.st_mtime stats.st_ctime)

let now ~content_type look =
  let file etag content = Some { plain = form ~content_type etag content; gzipped = None } in
  match Disk.now look with
  | Whole text -> file (Etag.generate text) (in_memory text)
  | Larger found -> file (tag_of_stats found.stats) (Disk.content ~may_grow:true found)
  | Gone -> None

(* -- Files that stay the same ---------------------------------------------------- *)

type item = { name : string; content_type : string; is_text : bool; found : Disk.file }

let size item = item.found.stats.st_size

(* The hash of a file, and its content if somebody wants to keep it. *)
let read ~keep item =
  let kept = Buffer.create (if keep then size item else 0) in
  let hash = ref Digestif.SHA256.empty in
  Disk.read item.found (fun block ->
    hash := Digestif.SHA256.feed_string !hash block;
    if keep then Buffer.add_string kept block);
  Digestif.SHA256.get !hash, Buffer.contents kept

module Hashes = Map.Make (struct
  type t = Digestif.SHA256.t

  let compare = Digestif.SHA256.unsafe_compare
end)

(* The gzip form of each text that gets smaller, by the hash of the text, and what is left
   of [room]. A text that is larger than that is not compressed. *)
let compress ~room texts =
  let add (gzip_forms, room) item =
    if size item > room then gzip_forms, room
    else
      let hash, text = read ~keep:true item in
      let gzipped = Compress.gzip text in
      if String.length gzipped >= String.length text || Hashes.mem hash gzip_forms then
        gzip_forms, room
      else Hashes.add hash gzipped gzip_forms, room - String.length gzipped
  in
  List.fold_left add (Hashes.empty, room) texts

let prepare ~gzip_forms ~keep item =
  let hash, text = read ~keep item in
  let form = form ~content_type:item.content_type in
  let content = if keep then in_memory text else Disk.content ~may_grow:false item.found in
  let plain = form (Etag.of_sha256 hash) content in
  match Hashes.find_opt hash gzip_forms with
  | None -> hash, { plain; gzipped = None }
  | Some text ->
    let one_of_two = with_field "vary" "Accept-Encoding" in
    let gzipped =
      form (Etag.generate text) (in_memory text) |> with_field "content-encoding" "gzip"
    in
    hash, { plain = one_of_two plain; gzipped = Some (one_of_two gzipped) }

type loaded = { name : string; hash : Digestif.SHA256.t; file : t }

let report ~memory dir ~files on_disk =
  let line =
    Printf.sprintf
      "Static: %d of the %d files in %S do not fit into ~memory (%d bytes), and are read from the \
       disk for each request."
      (List.length on_disk) files dir memory
  in
  match List.find_opt (fun (item, file) -> item.is_text && Option.is_none file.gzipped) on_disk with
  | None -> Logger.info "%s" line
  | Some (text, _) -> Logger.warn "%s Texts such as %S are sent without gzip." line text.name

(* The gzip forms are the first ones in the memory: a text is much smaller with gzip, and what
   comes from the disk is sent as it is. Then come the texts, and then what is compressed
   already. Of each, the small ones are first. *)
let load ~types ~memory dir files =
  let texts, others =
    files
    |> List.map (fun (name, found) ->
         let content_type = Media_type.of_name types name in
         { name; content_type; is_text = Media_type.compresses types content_type; found })
    |> List.stable_sort (fun a b -> Int.compare (size a) (size b))
    |> List.partition (fun item -> item.is_text)
  in
  let gzip_forms, room = compress ~room:memory texts in
  let add (room, on_disk, loaded) item =
    let keep = size item <= room in
    let hash, file = prepare ~gzip_forms ~keep item in
    let loaded = { name = item.name; hash; file } :: loaded in
    if keep then room - size item, on_disk, loaded else room, (item, file) :: on_disk, loaded
  in
  let _, on_disk, loaded = List.fold_left add (room, [], []) (texts @ others) in
  if List.length on_disk > List.length files then report ~memory dir ~files:(List.length files) (List.rev on_disk);
  loaded
