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
  names : string list;  (* of the parameters *)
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
  else if s = "." || s = ".." || not (String.is_valid_utf_8 s) then
    refuse text "has a segment that no request has"
  else Literal s

let names_of segments =
  List.filter_map (function Parameter name -> Some name | Literal _ -> None) segments

let make_pattern text segments ~has_star =
  let names = names_of segments in
  if List.compare_lengths (List.sort_uniq String.compare names) names <> 0 then
    refuse text "has two parameters with the same name";
  { text; segments; has_star; names }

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
  make_pattern text (List.map (segment text) before_star) ~has_star

(* The pattern of a route in a scope. *)
let below prefix pattern =
  match pattern with
  | { segments = [ Literal "" ]; has_star = false; _ } -> prefix
  | { text; segments; has_star; _ } ->
    make_pattern (prefix.text ^ text) (prefix.segments @ segments) ~has_star

(* Routes *)

(* The middlewares of one [scope] or [through]. They are applied once, however many
   routes there are and whatever becomes of a request, so what they are applied to
   has to go on to where this request goes. Two routes have been in the same group
   when they have the same layer, and not only an equal one. *)
type layer = {
  depth : int;  (* how many segments the prefix has, 0 for [through] *)
  run : handler;
}

let go_on req = Request.Private.next req req

let layer ~depth middlewares =
  { depth; run = List.fold_right (fun add inner -> add inner) middlewares go_on }

(* [handler], with these layers around it. *)
let rec inside layers handler req =
  match layers with
  | [] -> handler req
  | { run; _ } :: layers -> run (Request.Private.with_next (inside layers handler) req)

type route = {
  meth : Http.Method.t;
  pattern : pattern;
  layers : layer list;  (* the outermost first *)
  handler : handler;
  operation : Operation.t option;  (* what it says about itself *)
}

let meth route = route.meth
let pattern route = route.pattern.text

let route meth text handler =
  { meth; pattern = parse text; layers = []; handler; operation = None }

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
  let layer = layer ~depth:(List.length prefix.segments) middlewares in
  List.map
    (fun route ->
      { route with pattern = below prefix route.pattern; layers = layer :: route.layers })
    routes

let through middlewares routes =
  let layer = layer ~depth:0 middlewares in
  List.map (fun route -> { route with layers = layer :: route.layers }) routes

let rec common a b =
  match a, b with
  | layer :: a, other :: b when layer == other -> layer :: common a b
  | _ :: _, _ :: _ | [], _ | _, [] -> []

(* The tree of all patterns *)

(* All routes for the same paths. *)
type place = {
  routes : route list;
  names : string list;  (* of the parameters, for what is not for one of the routes *)
}

(* A scope, for the paths below its prefix. *)
type owner = {
  names : string list;
  layers : layer list;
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

(* Where [path] leads, the most specific place first, and after those here
   [elsewhere]. What is below the prefix of a scope belongs to that scope, and there
   is no way out of it: a route outside, for more paths than these, must not answer
   for one that the scope does not have. *)
let rec places tree path values elsewhere : found Seq.t =
 fun () ->
  let elsewhere = if Option.is_some tree.owner then Seq.empty else elsewhere in
  let and_then place ~rest elsewhere =
    match place with
    | None -> elsewhere
    | Some place -> Seq.cons { place; values = List.rev values; rest } elsewhere
  in
  match path with
  | [] -> and_then tree.here ~rest:[] elsewhere ()
  | segment :: further -> (
      let star = and_then tree.star ~rest:path elsewhere in
      let parameter =
        match tree.parameter with
        | Some tree when segment <> "" -> places tree further (segment :: values) star
        | Some _ | None -> star
      in
      match Names.find_opt segment tree.literals with
      | Some tree -> places tree further values parameter ()
      | None -> parameter ())

(* The scope that has [path], the innermost one. *)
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

(* Which way a request goes *)

type way =
  | To of route * found
  | For_other_methods of found * found list
  | Nowhere

let route_for meth { place; _ } =
  let with_method meth = List.find_opt (fun route -> route.meth = meth) place.routes in
  match with_method meth, meth with
  | None, `HEAD -> with_method `GET
  | route, _ -> route

let way tree meth path =
  let places = places tree path [] Seq.empty in
  let fits found = Option.map (fun route -> (route, found)) (route_for meth found) in
  match Seq.find_map fits places with
  | Some (route, found) -> To (route, found)
  | None -> (
      match List.of_seq places with
      | [] -> Nowhere
      | first :: others -> For_other_methods (first, others))

(* The path "/" has no segments, but the pattern "/" has an empty one. *)
let segments_of : string list -> string list = function
  | [] -> [ "" ]
  | segments -> segments

(* The same path with a slash at the end, or without the one that it has. *)
let other_spelling req =
  let { Kirin_http.Target.path; segments; query } = Request.target req in
  let with_query path =
    match query with
    | None -> path
    | Some query -> path ^ "?" ^ query
  in
  match List.rev segments with
  | [] -> None
  | "" :: before ->
    let path = String.sub path 0 (String.length path - 1) in
    Some (segments_of (List.rev before), with_query path)
  | _ :: _ -> Some (segments @ [ "" ], with_query (path ^ "/"))

(* What the router answers itself *)

let for_other_methods places req =
  let methods { place; _ } = List.map (fun route -> route.meth) place.routes in
  let declared = List.concat_map methods places in
  let automatic = if List.mem `GET declared then [ `OPTIONS; `HEAD ] else [ `OPTIONS ] in
  let allowed =
    List.map Http.Method.to_string (automatic @ declared)
    |> List.sort_uniq String.compare
    |> String.concat ", "
  in
  (if Request.meth req = `OPTIONS then Response.empty `No_content
   else Response.problem `Method_not_allowed)
  |> Response.set_header "allow" allowed

(* A browser would keep a 308 for good. When the application changes its mind about
   the slash, it would send that browser around in a circle. *)
let sent_to location _ =
  Response.redirect location ~status:`Permanent_redirect
  |> Response.set_header "cache-control" "no-cache"

(* https://fetch.spec.whatwg.org/#cors-preflight-request *)
let preflight_method req =
  if Request.meth req = `OPTIONS then
    Option.map Http.Method.of_string (Request.header "access-control-request-method" req)
  else None

let parameters names values : Request.params = List.combine names values

(* [handler], for a request that goes to [route]. *)
let as_for route found ?pattern handler req =
  let params = parameters route.pattern.names found.values in
  Request.Private.on_route req ~pattern ~params ~rest:found.rest |> inside route.layers handler

(* [handler], for an answer that tells which routes there are at these places. So it
   goes through every scope that one of them is in. When they were made in different
   ones, the scope that has the path stands for them. *)
let as_for_all tree path (first, others) handler req =
  let routes = List.concat_map (fun { place; _ } -> place.routes) (first :: others) in
  let in_common =
    match routes with
    | [] -> []
    | route :: routes ->
      List.fold_left (fun layers (route : route) -> common layers route.layers) route.layers routes
  in
  let is_in_another_scope (route : route) =
    List.filteri (fun i _ -> i >= List.length in_common) route.layers
    |> List.exists (fun layer -> layer.depth > 0)
  in
  let params = parameters first.place.names first.values in
  let layers, params =
    match owner_of tree path [] with
    | Some (owner, values) when List.exists is_in_another_scope routes ->
      (owner.layers, parameters owner.names values @ params)
    | Some _ | None -> (in_common, params)
  in
  Request.Private.on_route req ~pattern:None ~params ~rest:first.rest |> inside layers handler

let as_for_nobody tree path handler req =
  match owner_of tree path [] with
  | None -> handler req
  | Some (owner, values) ->
    Request.Private.on_route req ~pattern:None ~params:(parameters owner.names values) ~rest:[]
    |> inside owner.layers handler

let answer tree req =
  let meth = Request.meth req in
  let path = segments_of (Request.target req).segments in
  match way tree meth path with
  | To (route, found) -> as_for route found ~pattern:route.pattern.text route.handler req
  | For_other_methods (first, others) -> (
      let answer = for_other_methods (first :: others) in
      (* A browser asks whether a page from another site may use a route: the
         middlewares of that route decide that. *)
      match Option.map (fun meth -> way tree meth path) (preflight_method req) with
      | Some (To (route, found)) -> as_for route found answer req
      | Some (For_other_methods _ | Nowhere) | None ->
        as_for_all tree path (first, others) answer req)
  | Nowhere -> (
      let sent =
        Option.map
          (fun (path, location) -> (way tree meth path, path, sent_to location))
          (other_spelling req)
      in
      match sent with
      | Some (To (route, found), _, answer) -> as_for route found answer req
      | Some (For_other_methods (first, others), path, answer) ->
        as_for_all tree path (first, others) answer req
      | Some (Nowhere, _, _) | None ->
        as_for_nobody tree path (fun _ -> Response.not_found ()) req)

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

(* A scope puts its prefix before a pattern, and the prefix can have parameters. So only
   now is it clear which ones a route has. *)
let check_operation route =
  let { text; names; _ } = route.pattern in
  Option.iter (Operation.check_path ~pattern:text names) route.operation

(* The routes by their shape, if nothing is wrong with the list. *)
let checked routes =
  let shapes = by_shape routes in
  check_conflicts shapes;
  List.iter check_operation routes;
  shapes

(* The scopes that [route] is in: the segments of the whole prefix, and the layers
   down to there. *)
let scopes_of (route : route) =
  let rec go before depth = function
    | [] -> []
    | layer :: layers ->
      let before = before @ [ layer ] and depth = depth + layer.depth in
      let further = go before depth layers in
      if layer.depth = 0 then further
      else (List.filteri (fun i _ -> i < depth) route.pattern.segments, before) :: further
  in
  go [] 0 route.layers

let make_tree shapes routes =
  let add_place (shapes, has_star) routes tree =
    match routes with
    | [] -> tree
    | first :: _ ->
      let place = Some { routes; names = first.pattern.names } in
      change shapes
        (fun tree -> if has_star then { tree with star = place } else { tree with here = place })
        tree
  in
  let add_owner tree (segments, layers) =
    change (List.map shape segments)
      (fun tree ->
        match tree.owner with
        | Some _ -> tree
        | None -> { tree with owner = Some { names = names_of segments; layers } })
      tree
  in
  List.fold_left add_owner (Shapes.fold add_place shapes empty) (List.concat_map scopes_of routes)

let on_exception = Failures.on_exception

let router ?on_exception routes =
  let tree = make_tree (checked routes) routes in
  match on_exception with
  | None -> answer tree
  | Some on_exception ->
    fun req ->
      let req = Request.Private.with_on_exception on_exception req in
      (try answer tree req with
       | exn ->
         let backtrace = Printexc.get_raw_backtrace () in
         (* Whoever is further out does not know [on_exception], and finds the
            response that it has made. *)
         if not (Failures.is_cancelled ()) then
           ignore (Failures.answer req exn backtrace : Response.t);
         Printexc.raise_with_backtrace exn backtrace)

module Private = struct
  type nonrec segment = segment =
    | Literal of string
    | Parameter of string

  let segments route = route.pattern.segments

  let describe operation route =
    if route.pattern.has_star then
      Operation.refuse operation.Operation.meth route.pattern.text
        "ends with a star, and OpenAPI has nothing for that. Make this one with Kirin.Router.route";
    { route with operation = Some operation }

  let operation route = route.operation

  let described routes =
    let (_ : route list Shapes.t) = checked routes in
    List.filter_map
      (fun route -> Option.map (fun operation -> (route, operation)) route.operation)
      routes
end
