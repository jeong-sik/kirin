type handler = Request.t -> Response.t
type middleware = handler -> handler

(* Patterns *)

type segment =
  | Literal of string
  | Parameter of string

type pattern = {
  text : string;
  segments : segment list;  (* the last one is empty after a slash at the end *)
  has_star : bool;
}

let refuse text why = invalid_arg (Printf.sprintf "Kirin.Router: the pattern %S %s" text why)

(* So that nobody takes "/:name.json" or "/:path*" for more than they are. *)
let is_name s =
  s <> ""
  && String.for_all
       (function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '-' -> true | _ -> false)
       s

let segment text s =
  let has c = String.contains s c in
  if String.starts_with ~prefix:":" s then
    let name = String.sub s 1 (String.length s - 1) in
    if is_name name then Parameter name
    else refuse text "has a parameter whose name is not of letters, digits, _ and -"
  else if has '*' then refuse text "has a star that is not its last segment"
  else if has '?' || has '#' then refuse text "is for a path, which ends before the ?"
  else if has '%' then
    refuse text "is compared with the decoded path, and needs the character instead of its code"
  else if s = "." || s = ".." then refuse text "has a segment that no request has"
  else Literal s

let names segments =
  List.filter_map (function Parameter name -> Some name | Literal _ -> None) segments

let check_names { text; segments; _ } =
  let names = names segments in
  if List.compare_lengths (List.sort_uniq String.compare names) names <> 0 then
    refuse text "has two parameters with the same name"

let parse text =
  let parts =
    match String.split_on_char '/' text with
    | "" :: (_ :: _ as parts) -> parts
    | _ -> refuse text "does not begin with a slash"
  in
  let before_star, has_star =
    match List.rev parts with
    | "*" :: before -> (List.rev before, true)
    | _ -> (parts, false)
  in
  let inner = if has_star then before_star else List.rev (List.tl (List.rev before_star)) in
  if List.mem "" inner then refuse text "has two slashes in a row";
  let pattern = { text; segments = List.map (segment text) before_star; has_star } in
  check_names pattern;
  pattern

(* The pattern of a route in a scope. *)
let below prefix pattern =
  match pattern with
  | { segments = [ Literal "" ]; has_star = false; text = _ } -> prefix
  | { text; segments; has_star } ->
    let pattern =
      { text = prefix.text ^ text; segments = prefix.segments @ segments; has_star }
    in
    check_names pattern;
    pattern

(* Routes *)

(* The middlewares of one [scope] or [through]. Two routes have been in the same
   one when they have the same layer, and not only an equal one. *)
type layer = {
  depth : int;  (* how many segments the prefix has, 0 for [through] *)
  middlewares : middleware list;
}

type route = {
  meth : Http.Method.t;
  pattern : pattern;
  layers : layer list;  (* the outermost first *)
  handler : handler;
}

let meth route = route.meth
let pattern route = route.pattern.text
let route meth text handler = { meth; pattern = parse text; layers = []; handler }
let get text = route `GET text
let post text = route `POST text
let put text = route `PUT text
let patch text = route `PATCH text
let delete text = route `DELETE text
let head text = route `HEAD text
let options text = route `OPTIONS text

let scope text middlewares routes =
  let prefix = parse text in
  (match List.rev prefix.segments with
   | _ when prefix.has_star -> refuse text "is no prefix, because it ends with a star"
   | Literal "" :: _ -> refuse text "is no prefix, because it ends with a slash"
   | (Literal _ | Parameter _) :: _ | [] -> ());
  let layer = { depth = List.length prefix.segments; middlewares } in
  List.map
    (fun route ->
      { route with pattern = below prefix route.pattern; layers = layer :: route.layers })
    routes

let through middlewares routes =
  let layer = { depth = 0; middlewares } in
  List.map (fun route -> { route with layers = layer :: route.layers }) routes

let rec common a b =
  match a, b with
  | layer :: a, other :: b when layer == other -> layer :: common a b
  | _ :: _, _ :: _ | [], _ | _, [] -> []

(* The layers that all of [routes] are in. *)
let common_layers = function
  | [] -> []
  | first :: others ->
    List.fold_left (fun layers route -> common layers route.layers) first.layers others

(* A failure becomes a response as far inside as possible, so that all the
   middlewares around it see one. *)

let failed req failure = Failures.response ~line:(Failures.line_of_request req) failure
let on_exception req exn backtrace = failed req (Raised (exn, backtrace))

let is_cancelled () =
  match Eio.Fiber.is_cancelled () with
  | is_cancelled -> is_cancelled
  (* A test may call a handler without an event loop. *)
  | exception Effect.Unhandled _ -> false

let catching on_exception handler req =
  try handler req with
  | exn -> (
      let backtrace = Printexc.get_raw_backtrace () in
      if is_cancelled () then Printexc.raise_with_backtrace exn backtrace
      else
        match exn with
        | Kirin_http.Body.Failed error -> failed req (Bad_body error)
        | exn -> on_exception req exn backtrace)

let in_time handler req =
  match Request.within_its_time handler req with
  | Ok response -> response
  | Error `Timeout -> failed req Slow_handler

(* The tree of all patterns. What stands in it was made with the router: a
   middleware gets its handler once, and not for every request. *)

type entry = {
  text : string;
  names : string list;
  run : handler;
  (* For a browser that asks whether a page from another site may use this route:
     the middlewares of the route decide that. *)
  preflight : handler;
}

(* All routes for the same paths. *)
type place = {
  entries : (Http.Method.t * entry) list;
  names : string list;
  other_method : handler;
}

(* A scope, for the paths below it that have no route. *)
type owner = {
  names : string list;
  no_route : handler;
}

module Names = Map.Make (String)

type tree = {
  literals : tree Names.t;
  parameter : tree option;
  here : place option;  (* for a path that ends here *)
  star : place option;  (* for one that goes on *)
  owner : owner option;
}

let empty = { literals = Names.empty; parameter = None; here = None; star = None; owner = None }

(* What a segment has to be: this text, or any. *)
type shape = string option

let shape : segment -> shape = function
  | Literal s -> Some s
  | Parameter _ -> None

let rec change shapes fn tree =
  match shapes with
  | [] -> fn tree
  | Some s :: shapes ->
    let below = Option.value (Names.find_opt s tree.literals) ~default:empty in
    { tree with literals = Names.add s (change shapes fn below) tree.literals }
  | None :: shapes ->
    let below = Option.value tree.parameter ~default:empty in
    { tree with parameter = Some (change shapes fn below) }

type found = {
  place : place;
  values : string list;  (* of the parameters *)
  rest : string list;
}

(* Where [path] leads, the most specific place first. *)
let rec places tree path values : found Seq.t =
 fun () ->
  match path with
  | [] -> (
      match tree.here with
      | None -> Seq.Nil
      | Some place -> Seq.return { place; values = List.rev values; rest = [] } ())
  | segment :: further ->
    let literal () =
      match Names.find_opt segment tree.literals with
      | None -> Seq.Nil
      | Some tree -> places tree further values ()
    in
    let parameter () =
      match tree.parameter with
      | Some tree when segment <> "" -> places tree further (segment :: values) ()
      | Some _ | None -> Seq.Nil
    in
    let star () =
      match tree.star with
      | None -> Seq.Nil
      | Some place -> Seq.return { place; values = List.rev values; rest = path } ()
    in
    Seq.append literal (Seq.append parameter star) ()

(* The scope with the most specific prefix of [path]. *)
let rec owner_of tree path values =
  let below =
    match path with
    | [] -> None
    | segment :: further -> (
        let in_literal =
          Option.bind (Names.find_opt segment tree.literals) (fun tree ->
            owner_of tree further values)
        in
        match in_literal, tree.parameter with
        | Some _, _ -> in_literal
        | None, Some tree when segment <> "" -> owner_of tree further (segment :: values)
        | None, (Some _ | None) -> None)
  in
  match below, tree.owner with
  | Some _, _ -> below
  | None, Some owner -> Some (owner, List.rev values)
  | None, None -> None

(* The path "/" has no segments, but the pattern "/" has an empty one. *)
let segments_of : string list -> string list = function
  | [] -> [ "" ]
  | segments -> segments

let path_of req = segments_of (Request.target req).segments
let entry_for meth place = List.assoc_opt meth place.entries

let entry_in meth found =
  let entry =
    match entry_for meth found.place, meth with
    | None, `HEAD -> entry_for `GET found.place
    | entry, _ -> entry
  in
  Option.map (fun entry -> (entry, found)) entry

(* What the router answers itself *)

let allowed found =
  let declared = List.concat_map (fun { place; _ } -> List.map fst place.entries) found in
  let automatic = if List.mem `GET declared then [ `OPTIONS; `HEAD ] else [ `OPTIONS ] in
  List.map Http.Method.to_string (automatic @ declared)
  |> List.sort_uniq String.compare
  |> String.concat ", "

(* The same path with a slash at the end, or without the one that it has. *)
let other_spelling tree req =
  let { Kirin_http.Target.path; segments; query } = Request.target req in
  let other =
    match List.rev segments with
    | [] -> None
    | "" :: before -> Some (List.rev before, String.sub path 0 (String.length path - 1))
    | _ :: _ -> Some (segments @ [ "" ], path ^ "/")
  in
  match other with
  | Some (segments, path) when not (Seq.is_empty (places tree segments [])) ->
    Some (match query with None -> path | Some query -> path ^ "?" ^ query)
  | Some _ | None -> None

let no_handler tree req =
  match List.of_seq (places tree (path_of req) []) with
  | _ :: _ as found ->
    let answer =
      if Request.meth req = `OPTIONS then Response.empty `No_content
      else Response.problem `Method_not_allowed
    in
    Response.set_header "allow" (allowed found) answer
  | [] -> (
      match other_spelling tree req with
      | None -> Response.not_found ()
      | Some location ->
        (* A browser would keep a 308 for good. When the application changes its
           mind about the slash, it would send that browser around in a circle. *)
        Response.redirect location ~status:`Permanent_redirect
        |> Response.set_header "cache-control" "no-cache")

(* https://fetch.spec.whatwg.org/#cors-preflight-request *)
let preflight_method req =
  if Request.meth req = `OPTIONS then
    Option.map Http.Method.of_string (Request.header "access-control-request-method" req)
  else None

let answer tree req =
  let path = path_of req in
  let places = places tree path [] in
  let go ?pattern ~names { values; rest; _ } =
    Request.on_route req ~pattern ~params:(List.combine names values) ~rest
  in
  let find meth = Seq.find_map (entry_in meth) places in
  match find (Request.meth req) with
  | Some ((entry : entry), found) -> entry.run (go found ~pattern:entry.text ~names:entry.names)
  | None -> (
      match Option.bind (preflight_method req) find, Seq.uncons places with
      | Some ((entry : entry), found), _ -> entry.preflight (go found ~names:entry.names)
      | None, Some (found, _) -> found.place.other_method (go found ~names:found.place.names)
      | None, None -> (
          match owner_of tree path [] with
          | Some (owner, values) ->
            let params = List.combine owner.names values in
            owner.no_route (Request.on_route req ~pattern:None ~params ~rest:[])
          | None -> no_handler tree req))

(* Making it *)

module Shapes = Map.Make (struct
  type t = shape list * bool  (* [true] with a star *)

  let compare = compare
end)

let by_shape routes =
  let add shapes route =
    let key = (List.map shape route.pattern.segments, route.pattern.has_star) in
    let before = Option.value (Shapes.find_opt key shapes) ~default:[] in
    Shapes.add key (before @ [ route ]) shapes
  in
  List.fold_left add Shapes.empty routes

(* Two of these routes, which have the same shape, for each method that they both
   have. *)
let rec conflicts = function
  | [] -> []
  | route :: others ->
    List.filter (fun other -> other.meth = route.meth) others
    |> List.map (fun other -> (route, other))
    |> fun with_route -> with_route @ conflicts others

let check_conflicts shapes =
  let describe route = Http.Method.to_string route.meth ^ " " ^ route.pattern.text in
  let line (a, b) = Printf.sprintf "\n  %s and %s" (describe a) (describe b) in
  match List.concat_map (fun (_, routes) -> conflicts routes) (Shapes.bindings shapes) with
  | [] -> ()
  | conflicts ->
    invalid_arg
      ("Kirin.router: two routes for the same requests:"
       ^ String.concat "" (List.map line conflicts))

(* The scopes that [route] is in: the segments of the whole prefix, and the layers
   down to there. *)
let scopes_of route =
  let rec go before depth = function
    | [] -> []
    | layer :: layers ->
      let before = before @ [ layer ] and depth = depth + layer.depth in
      let further = go before depth layers in
      if layer.depth = 0 then further
      else (List.filteri (fun i _ -> i < depth) route.pattern.segments, before) :: further
  in
  go [] 0 route.layers

let router ?(on_exception = on_exception) routes =
  let catching handler = catching on_exception handler in
  let in_layers layers handler =
    let handler = in_time (catching handler) in
    match List.concat_map (fun layer -> layer.middlewares) layers with
    | [] -> handler
    | middlewares ->
      in_time (List.fold_right (fun add inner -> catching (add inner)) middlewares handler)
  in
  (* The answers for requests without a handler need the whole tree, and are in
     it themselves. *)
  let tree = ref empty in
  let no_handler req = no_handler !tree req in
  let entry_of route =
    ( route.meth,
      {
        text = route.pattern.text;
        names = names route.pattern.segments;
        run = in_layers route.layers route.handler;
        preflight = in_layers route.layers no_handler;
      } )
  in
  let place_of routes =
    {
      entries = List.map entry_of routes;
      names = names (List.hd routes).pattern.segments;
      other_method = in_layers (common_layers routes) no_handler;
    }
  in
  let shapes = by_shape routes in
  check_conflicts shapes;
  let add_place (shapes, has_star) routes =
    let place = Some (place_of routes) in
    change shapes (fun tree ->
      if has_star then { tree with star = place } else { tree with here = place })
  in
  let add_owner tree (segments, layers) =
    change (List.map shape segments)
      (fun tree ->
        match tree.owner with
        | Some _ -> tree
        | None ->
          let no_route = in_layers layers no_handler in
          { tree with owner = Some { names = names segments; no_route } })
      tree
  in
  let with_places = Shapes.fold add_place shapes empty in
  tree := List.fold_left add_owner with_places (List.concat_map scopes_of routes);
  let tree = !tree in
  fun req -> answer tree req
