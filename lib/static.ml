module Names = Map.Make (String)

(* -- Names and URLs --------------------------------------------------------- *)

type t = {
  dir : string;
  types : Media_type.table;
  prefix : string;  (* of every URL, without a slash at the end *)
  above : string list;  (* the same, decoded *)
  find : string -> Served_file.t option;
  name_in_url : string -> string option;
  urls : (string * string) list;
  version : string;
}

let encode =
  Octets.escape ~plain:(function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '.' | '_' | '~' | '/' -> true
    | _ -> false)

let url_of ~prefix name = prefix ^ "/" ^ encode name

(* [hashed] are the names of the files, each with the one that has the hash. *)
let make ~at ~types dir ~find ~name_in_url ~hashed =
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
    let urls = List.map (fun (name, hashed) -> name, url_of ~prefix hashed) hashed in
    let (Strong version | Weak version : Etag.t) = Etag.weak (List.map snd urls) in
    { dir; types; prefix; above; find; name_in_url; urls; version }
  | Ok _ | Error _ -> refuse ()

let name_in_url ~by t name =
  match t.name_in_url name with
  | Some in_url -> in_url
  | None -> invalid_arg (Printf.sprintf "Static.%s: there is no file %S in %S" by name t.dir)

let url t name = url_of ~prefix:t.prefix (name_in_url ~by:"url" t name)
let urls t = t.urls
let version t = t.version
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

let default_memory = 64 * 1024 * 1024
let ask_each_time (_ : string) = Cache_control.no_cache

let load ?(types = Media_type.default) ?(cache = ask_each_time) ?(for_one_user = false)
    ?(hidden = []) ?(codings = [ Compress.gzip ]) ?(memory = default_memory) ~at dir =
  let codings = Compress.distinct codings in
  match Served_file.load ~types ~codings ~memory dir (Directory.list ~hidden dir) with
  | exception Disk.Unreadable { path; reason } -> Error { path; reason }
  | files ->
    let with_policy policy =
      Served_file.with_cache (if for_one_user then Cache_control.for_one_user policy else policy)
    in
    let add (by_name, by_hash) ({ name; hash; file } : Served_file.loaded) =
      let hashed = with_hash hash name in
      ( Names.add name (hashed, with_policy (cache name) file) by_name,
        Names.add hashed (with_policy Cache_control.immutable file) by_hash )
    in
    let by_name, by_hash = List.fold_left add (Names.empty, Names.empty) files in
    let find name =
      match Names.find_opt name by_hash with
      | Some file -> Some file
      | None -> Option.map snd (Names.find_opt name by_name)
    in
    let name_in_url name = Option.map fst (Names.find_opt name by_name) in
    let hashed = Names.bindings (Names.map fst by_name) in
    Ok (make ~at ~types dir ~find ~name_in_url ~hashed)

let load_exn ?types ?cache ?for_one_user ?hidden ?codings ?memory ~at dir =
  match load ?types ?cache ?for_one_user ?hidden ?codings ?memory ~at dir with
  | Ok t -> t
  | Error error -> failwith ("Static.load: " ^ error_to_string error)

(* -- Files that change ------------------------------------------------------- *)

let live ?(types = Media_type.default) ?(cache = ask_each_time) ?(hidden = []) ~at dir =
  let look name () = Directory.find ~hidden dir name in
  let find name =
    Served_file.now ~content_type:(Media_type.of_name types name) (look name)
    |> Option.map (Served_file.with_cache (cache name))
  in
  let name_in_url name = Option.map (fun _ -> name) (look name ()) in
  make ~at ~types dir ~find ~name_in_url ~hashed:[]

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
  Response.redirect ~status:`Temporary_redirect
    (String.concat "/" ((t.prefix :: List.map encode rest) @ [ "" ]) ^ query)

(* Unless the answer has a policy of its own. *)
let for_nobody _ (response : Response.t) =
  if Http.Header.mem response.headers "cache-control" then response
  else Cache_control.(set no_store) response

let without_file t next req (target : Kirin_http.Target.t) rest =
  let is_there name = Option.is_some (t.name_in_url name) in
  if Option.fold (name_of (rest @ [ "" ])) ~none:false ~some:is_there then
    to_directory t target rest
  else if Option.fold (name_of rest) ~none:false ~some:has_hash then
    Middleware.on_response for_nobody next req
  else next req

let middleware t next (req : Request.t) =
  let target = Request.target req in
  (* The path [/] has no segments, but it ends in a slash. *)
  let segments = if target.path = "/" then [ "" ] else target.segments in
  match req.meth, below t.above segments with
  | (`GET | `HEAD), Some rest -> (
      match Option.bind (name_of rest) t.find with
      | Some file -> Served_file.answer req file
      | None -> without_file t next req target rest)
  | _, _ -> next req

(* -- One file ------------------------------------------------------------------- *)

(* Whether the client names this type in its Accept field. Browsers do that for a page that
   somebody opens. For a script or a picture in a page they take anything. *)
let asks_for media_type (req : Request.t) =
  Http.Header.get_multi req.headers "accept"
  |> List.concat_map Weighted_list.parse
  |> List.exists (fun (named, weight) -> weight > 0 && Header_value.main named = media_type)

let page t name =
  ignore (name_in_url ~by:"page" t name : string);
  let media_type = Header_value.main (Media_type.of_name t.types name) in
  let is_of_a_file name =
    has_hash name
    || Option.fold (Media_type.find t.types name) ~none:false ~some:(fun other ->
         Header_value.main other <> media_type)
  in
  let is_like_a_file (req : Request.t) =
    match List.rev (Request.target req).segments with
    | last :: _ -> is_of_a_file last
    | [] -> false
  in
  let for_nobody_else = Cache_control.(set no_store) in
  fun req ->
    match t.find name with
    | None -> Response.not_found ()
    | Some file ->
      if not (is_like_a_file req) then Served_file.answer req file
      else if asks_for media_type req then for_nobody_else (Served_file.answer req file)
      else Response.not_found ()

let file ?content_type path =
  let content_type =
    Option.value content_type ~default:(Media_type.of_name Media_type.default path)
  in
  if not (Kirin_http.Field.is_valid ("content-type", content_type)) then
    invalid_arg (Printf.sprintf "Static.file: %S is not a media type" content_type);
  fun req ->
    match Served_file.now ~content_type (fun () -> Disk.find path) with
    | Some file -> Served_file.answer req file
    | None -> Response.not_found ()
