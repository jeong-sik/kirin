module Names = Map.Make (String)

(* -- What is sent ----------------------------------------------------------- *)

(* The forms of one file: as it is, and with gzip when that is made and smaller. *)
type file = { plain : Representation.t; gzipped : Representation.t option }

let with_field name value (form : Representation.t) =
  { form with headers = Http.Header.add form.headers name value }

let form ~content_type etag content : Representation.t =
  let headers =
    Http.Header.of_list
      [ "content-type", content_type; "etag", Etag.to_string etag; "accept-ranges", "bytes" ]
  in
  { etag = Some etag; last_modified = None; headers; content }

let with_cache policy file =
  let with_policy = with_field "cache-control" (Cache_control.to_string policy) in
  { plain = with_policy file.plain; gzipped = Option.map with_policy file.gzipped }

let answer req file =
  match file.gzipped with
  | Some gzipped when Compress.accepts req -> Representation.answer req gzipped
  | Some _ | None -> Representation.answer req file.plain

(* The size and the times of a file on this machine. The time of the last change
   to the content is not enough: many tools set it to a fixed one, so that two
   builds are the same. *)
let tag_of_stats (stats : Unix.stats) =
  Etag.generate
    (Printf.sprintf "%d %d %h %h" stats.st_ino stats.st_size stats.st_mtime stats.st_ctime)

let as_it_is_now ~content_type (found : Disk.file) =
  let content = Disk.content ~may_grow:true found in
  { plain = form ~content_type (tag_of_stats found.stats) content; gzipped = None }

(* -- Names and URLs --------------------------------------------------------- *)

type t = {
  dir : string;
  prefix : string;  (* of every URL, without a slash at the end *)
  above : string list;  (* the same, decoded *)
  find : string -> file option;
  name_in_url : string -> string option;
}

let make ~at dir ~find ~name_in_url =
  let refuse () =
    invalid_arg (Printf.sprintf "Static: ~at:%S is not a path such as \"/assets\"" at)
  in
  match Kirin_http.Target.parse at with
  | Ok (None, { path; segments; query = None }) ->
    let prefix, above =
      match List.rev segments with
      | "" :: above -> String.sub path 0 (String.length path - 1), List.rev above
      | [] -> "", []
      | _ :: _ -> path, segments
    in
    if List.mem "" above then refuse ();
    { dir; prefix; above; find; name_in_url }
  | Ok _ | Error _ -> refuse ()

let encode =
  Octets.escape ~plain:(function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '.' | '_' | '~' | '/' -> true
    | _ -> false)

let url t name =
  match t.name_in_url name with
  | Some name -> t.prefix ^ "/" ^ encode name
  | None -> invalid_arg (Printf.sprintf "Static.url: there is no file %S in %S" name t.dir)

let digits_in_name = 8

(* [css/app.css] becomes [css/app.3f2a9c1d.css]. *)
let with_hash hash name =
  Printf.sprintf "%s.%s%s" (Filename.remove_extension name)
    (String.sub (Digestif.SHA256.to_hex hash) 0 digits_in_name)
    (Filename.extension name)

let is_hash text =
  String.length text = digits_in_name
  && String.for_all (function '0' .. '9' | 'a' .. 'f' -> true | _ -> false) text

(* Whether {!with_hash} may have made this name, for any content. *)
let has_hash name =
  match List.rev (String.split_on_char '.' (Filename.basename name)) with
  | last :: before :: rest -> is_hash last || (rest <> [] && is_hash before)
  | [ _ ] | [] -> false

(* -- Files that stay the same ----------------------------------------------- *)

type error = { path : string; reason : string }

let error_to_string { path; reason } = path ^ ": " ^ reason

(* The hash of a file, and its content if somebody wants to keep it. *)
let read ~keep (found : Disk.file) =
  let kept = Buffer.create (if keep then found.stats.st_size else 0) in
  let hash = ref Digestif.SHA256.empty in
  Disk.read found (fun block ->
    hash := Digestif.SHA256.feed_string !hash block;
    if keep then Buffer.add_string kept block);
  Digestif.SHA256.get !hash, Buffer.contents kept

(* A file with its hash, and what is left of the [memory]. *)
let store ~memory ~types ~content_type (found : Disk.file) =
  let size = found.stats.st_size in
  let keep = size <= memory in
  let hash, content = read ~keep found in
  let form = form ~content_type in
  let etag = Etag.of_sha256 hash in
  if not keep then
    hash, { plain = form etag (Disk.content ~may_grow:false found); gzipped = None }, memory
  else
    let in_memory text = Representation.content_of_body (String text) in
    let plain = form etag (in_memory content) in
    let memory = memory - size in
    let gzipped = if Media_type.compresses types content_type then Compress.gzip content else content in
    let gzipped_size = String.length gzipped in
    if gzipped_size >= size || gzipped_size > memory then hash, { plain; gzipped = None }, memory
    else
      let one_of_two = with_field "vary" "Accept-Encoding" in
      let gzipped =
        form (Etag.generate gzipped) (in_memory gzipped)
        |> with_field "content-encoding" "gzip"
        |> one_of_two
      in
      hash, { plain = one_of_two plain; gzipped = Some gzipped }, memory - gzipped_size

let default_memory = 64 * 1024 * 1024
let ask_each_time (_ : string) = Cache_control.no_cache

let load ?(types = Media_type.default) ?(cache = ask_each_time) ?(hidden = [])
    ?(memory = default_memory) ~at dir =
  let add (by_name, by_hash, memory) (name, found) =
    let content_type = Media_type.of_name types name in
    let hash, file, memory = store ~memory ~types ~content_type found in
    let hashed = with_hash hash name in
    ( Names.add name (hashed, with_cache (cache name) file) by_name,
      Names.add hashed (with_cache Cache_control.immutable file) by_hash,
      memory )
  in
  let by_size (_, (a : Disk.file)) (_, (b : Disk.file)) =
    Int.compare a.stats.st_size b.stats.st_size
  in
  match
    Directory.list ~hidden dir
    |> List.stable_sort by_size
    |> List.fold_left add (Names.empty, Names.empty, memory)
  with
  | exception Disk.Unreadable { path; reason } -> Error { path; reason }
  | by_name, by_hash, _ ->
    let find name =
      match Names.find_opt name by_hash with
      | Some file -> Some file
      | None -> Option.map snd (Names.find_opt name by_name)
    in
    let name_in_url name = Option.map fst (Names.find_opt name by_name) in
    Ok (make ~at dir ~find ~name_in_url)

let load_exn ?types ?cache ?hidden ?memory ~at dir =
  match load ?types ?cache ?hidden ?memory ~at dir with
  | Ok t -> t
  | Error error -> failwith ("Static.load: " ^ error_to_string error)

(* -- Files that change ------------------------------------------------------- *)

let live ?(types = Media_type.default) ?(cache = ask_each_time) ?(hidden = []) ~at dir =
  let find name =
    Directory.find ~hidden dir name
    |> Option.map (fun found ->
         as_it_is_now ~content_type:(Media_type.of_name types name) found
         |> with_cache (cache name))
  in
  let name_in_url name = Option.map (fun _ -> name) (Directory.find ~hidden dir name) in
  make ~at dir ~find ~name_in_url

(* -- Requests ----------------------------------------------------------------- *)

let index = "index.html"

(* What comes after [above] in a path. *)
let rec below above segments =
  match above, segments with
  | [], rest -> Some rest
  | a :: above, b :: rest when String.equal a b -> below above rest
  | _ :: _, _ -> None

(* The name of the file that the end of a path asks for. A segment can hold an
   encoded slash, which is not one between two directories. *)
let name_of segments =
  let is_part segment = segment <> "" && not (String.contains segment '/') in
  match List.rev segments with
  | "" :: directories when List.for_all is_part directories ->
    Some (String.concat "/" (List.rev (index :: directories)))
  | _ :: _ as parts when List.for_all is_part parts -> Some (String.concat "/" segments)
  | _ -> None

let to_directory t (target : Kirin_http.Target.t) rest =
  let query = Option.fold target.query ~none:"" ~some:(fun query -> "?" ^ query) in
  Response.redirect (String.concat "/" ((t.prefix :: List.map encode rest) @ [ "" ]) ^ query)

let is_there t name = Option.is_some (Option.bind name t.find)

let without_file t next req (target : Kirin_http.Target.t) rest =
  if is_there t (name_of (rest @ [ "" ])) then to_directory t target rest
  else
    let response : Response.t = next req in
    let is_other_version = Option.fold (name_of rest) ~none:false ~some:has_hash in
    if
      is_other_version && response.status = `Not_found
      && not (Http.Header.mem response.headers "cache-control")
    then Cache_control.(set no_store) response
    else response

let middleware t next (req : Request.t) =
  let target = Request.target req in
  (* The path [/] has no segments, but it ends in a slash. *)
  let segments = if target.path = "/" then [ "" ] else target.segments in
  match req.meth, below t.above segments with
  | (`GET | `HEAD), Some rest -> (
      match Option.bind (name_of rest) t.find with
      | Some file -> answer req file
      | None -> without_file t next req target rest)
  | _, _ -> next req

let file ?content_type path =
  let content_type =
    Option.value content_type ~default:(Media_type.of_name Media_type.default path)
  in
  if not (Kirin_http.Field.is_valid ("content-type", content_type)) then
    invalid_arg (Printf.sprintf "Static.file: %S is not a media type" content_type);
  fun req ->
    match Disk.find path with
    | Some found -> answer req (as_it_is_now ~content_type found)
    | None -> Response.not_found ()
