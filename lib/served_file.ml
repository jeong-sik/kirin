type t = {
  plain : Representation.t;  (* as it is *)
  coded : (Compress.coding * Representation.t) list;  (* the ones that are made and smaller *)
}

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

let map f file =
  { plain = f file.plain; coded = List.map (fun (coding, form) -> coding, f form) file.coded }

let with_cache policy = map (with_field "cache-control" (Cache_control.to_string policy))

let answer (req : Request.t) file =
  let accepted = Compress.accepted req (List.map fst file.coded) in
  let coded = List.map (fun coding -> List.assq coding file.coded) accepted in
  let is_known = Precondition.is_known req.headers in
  let is_theirs (form : Representation.t) = Option.fold form.etag ~none:false ~some:is_known in
  (* A client that has one of them need not load a better one, which a new release may have
     brought. *)
  match List.find_opt is_theirs (coded @ [ file.plain ]), coded with
  | Some form, _ | None, form :: _ -> Representation.answer req form
  | None, [] -> Representation.answer req file.plain

(* -- Files that change --------------------------------------------------------- *)

(* The size and the times of a file on this machine. The time of the last change
   to the content is not enough: many tools set it to a fixed one, so that two
   builds are the same. *)
let tag_of_stats (stats : Unix.stats) =
  Etag.generate
    (Printf.sprintf "%d %d %h %h" stats.st_ino stats.st_size stats.st_mtime stats.st_ctime)

let now ~content_type look =
  let file etag content = Some { plain = form ~content_type etag content; coded = [] } in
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

(* What is left of [room], and each text that gets smaller in [coding], by the hash of the text
   as it is. A text that is larger than [room] is not compressed. *)
let compress texts room coding =
  let add (room, forms) item =
    if size item > room then room, forms
    else
      let hash, text = read ~keep:true item in
      if Hashes.mem hash forms then room, forms
      else
        let compressed = Compress.encode coding text in
        if String.length compressed >= String.length text then room, forms
        else room - String.length compressed, Hashes.add hash compressed forms
  in
  let room, forms = List.fold_left add (room, Hashes.empty) texts in
  room, (coding, forms)

let prepare ~coded ~keep item =
  let hash, text = read ~keep item in
  let form = form ~content_type:item.content_type in
  let content = if keep then in_memory text else Disk.content ~may_grow:false item.found in
  let in_coding (coding, forms) =
    let of_text text =
      let form = form (Etag.generate text) (in_memory text) in
      coding, with_field "content-encoding" (Compress.name coding) form
    in
    Option.map of_text (Hashes.find_opt hash forms)
  in
  (* What one file gets does not depend on another one that has the same bytes. *)
  let coded = if item.is_text then List.filter_map in_coding coded else [] in
  let file = { plain = form (Etag.of_sha256 hash) content; coded } in
  hash, if List.is_empty file.coded then file else map (with_field "vary" "Accept-Encoding") file

type loaded = { name : string; hash : Digestif.SHA256.t; file : t }

let report ~codings ~memory dir ~files on_disk =
  let line =
    Printf.sprintf
      "Static: %d of the %d files in %S do not fit into ~memory (%d bytes), and are read from the \
       disk for each request."
      (List.length on_disk) files dir memory
  in
  let without (item, file) =
    let is_missing coding = not (List.mem_assq coding file.coded) in
    match if item.is_text then List.filter is_missing codings else [] with
    | [] -> None
    | missing -> Some (item.name, String.concat ", " (List.map Compress.name missing))
  in
  match List.find_map without on_disk with
  | None -> Logger.info "%s" line
  | Some (text, codings) -> Logger.warn "%s Texts such as %S are sent without %s." line text codings

(* The compressed forms are the first ones in the memory: they are much smaller, and what comes
   from the disk is sent as it is. Most clients take the first coding, so it has room for all
   texts before the next one has any. Then come the texts as they are, and then what is
   compressed already. Of each, the small ones are first. *)
let load ~types ~codings ~memory dir files =
  let texts, others =
    files
    |> List.map (fun (name, found) ->
         let content_type = Media_type.of_name types name in
         { name; content_type; is_text = Media_type.compresses types content_type; found })
    |> List.stable_sort (fun a b -> Int.compare (size a) (size b))
    |> List.partition (fun item -> item.is_text)
  in
  let room, coded = List.fold_left_map (compress texts) memory codings in
  let add (room, on_disk, loaded) item =
    let keep = size item <= room in
    let hash, file = prepare ~coded ~keep item in
    let loaded = { name = item.name; hash; file } :: loaded in
    if keep then room - size item, on_disk, loaded else room, (item, file) :: on_disk, loaded
  in
  let _, on_disk, loaded = List.fold_left add (room, [], []) (texts @ others) in
  if on_disk <> [] then report ~codings ~memory dir ~files:(List.length files) (List.rev on_disk);
  loaded
