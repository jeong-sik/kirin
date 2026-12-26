(** The cache in memory, for one caller: any sequence of calls gives the same
    results as a list that is searched from the beginning. *)

module Cache = Kirin.Cache

type step =
  | Set of string * int * float option  (* with its time to live *)
  | Get of string
  | Get_or_set of string * int
  | Remove of string
  | Remove_odd  (* every entry with an odd value *)
  | Clear
  | Wait of float

let show = function
  | Set (key, value, None) -> Printf.sprintf "Set (%s, %d)" key value
  | Set (key, value, Some ttl) -> Printf.sprintf "Set (%s, %d, %g s)" key value ttl
  | Get key -> "Get " ^ key
  | Get_or_set (key, value) -> Printf.sprintf "Get_or_set (%s, %d)" key value
  | Remove key -> "Remove " ^ key
  | Remove_odd -> "Remove_odd"
  | Clear -> "Clear"
  | Wait seconds -> Printf.sprintf "Wait %g s" seconds

let steps =
  let open QCheck.Gen in
  (* Few keys and times, so that they meet. *)
  let key = map (String.make 1) (char_range 'a' 'f') and value = int_range 0 99 in
  let ttl = option (oneof_list [ -1.; 0.; 1.; 2.; 3.; infinity ]) in
  let step =
    oneof_weighted
      [
        8, map3 (fun key value ttl -> Set (key, value, ttl)) key value ttl;
        8, map (fun key -> Get key) key;
        4, map2 (fun key value -> Get_or_set (key, value)) key value;
        2, map (fun key -> Remove key) key;
        1, return Remove_odd;
        1, return Clear;
        4, map (fun seconds -> Wait seconds) (oneof_list [ 0.5; 1.; 2. ]);
      ]
  in
  pair (int_range 0 5) (list_size (int_range 0 60) step)

(* -- The list ---------------------------------------------------------------------- *)

type entry = { key : string; value : int; expires : float }

type model = {
  now : float;
  entries : entry list;  (* the one used last first *)
  hits : int;
  misses : int;
  evictions : int;
  expirations : int;
}

let default_ttl = 2.
let without key entries = List.filter (fun entry -> entry.key <> key) entries

let set ~max_size model key value ttl =
  let expires = model.now +. Option.value ttl ~default:default_ttl in
  let entries = { key; value; expires } :: without key model.entries in
  let size = List.length entries in
  if size <= max_size then { model with entries }
  else
    {
      model with
      entries = List.filteri (fun i _ -> i < max_size) entries;
      evictions = model.evictions + size - max_size;
    }

let get model key =
  match List.find_opt (fun entry -> entry.key = key) model.entries with
  | None -> { model with misses = model.misses + 1 }, None
  | Some entry when entry.expires <= model.now ->
    ( {
        model with
        entries = without key model.entries;
        misses = model.misses + 1;
        expirations = model.expirations + 1;
      },
      None )
  | Some entry ->
    let entries = entry :: without key model.entries in
    { model with entries; hits = model.hits + 1 }, Some entry.value

(* -- Both ---------------------------------------------------------------------------- *)

(* What a call returns. *)
type result = Nothing | Value of int option | Removed of bool

let in_model ~max_size model = function
  | Set (key, value, ttl) -> set ~max_size model key value ttl, Nothing
  | Get key ->
    let model, value = get model key in
    model, Value value
  | Get_or_set (key, value) -> (
      match get model key with
      | model, Some value -> model, Value (Some value)
      | model, None -> set ~max_size model key value None, Value (Some value))
  | Remove key ->
    let is_good entry = entry.key = key && entry.expires > model.now in
    let removed = List.exists is_good model.entries in
    { model with entries = without key model.entries }, Removed removed
  | Remove_odd ->
    { model with entries = List.filter (fun { value; _ } -> value mod 2 = 0) model.entries }, Nothing
  | Clear -> { model with entries = [] }, Nothing
  | Wait seconds -> { model with now = model.now +. seconds }, Nothing

let in_cache time cache = function
  | Set (key, value, ttl) ->
    Cache.set ?ttl cache key value;
    Nothing
  | Get key -> Value (Cache.get cache key)
  | Get_or_set (key, value) -> Value (Some (Cache.get_or_set cache key (fun () -> value)))
  | Remove key -> Removed (Cache.remove cache key)
  | Remove_odd ->
    Cache.remove_if cache (fun _ value -> value mod 2 = 1);
    Nothing
  | Clear ->
    Cache.clear cache;
    Nothing
  | Wait seconds ->
    time := !time +. seconds;
    Nothing

let agrees (max_size, steps) =
  let time = ref 0. in
  let cache = Cache.create ~clock:(Hand_clock.make time) ~max_size ~default_ttl () in
  let check model step =
    let model, expected = in_model ~max_size model step in
    if in_cache time cache step <> expected then
      QCheck.Test.fail_reportf "another result of %s" (show step);
    let { hits; misses; evictions; expirations; entries; now = _ } = model in
    let stats =
      {
        Cache.hits; misses; evictions; expirations; max_size;
        current_size = List.length entries;
      }
    in
    if Cache.stats cache <> stats then
      QCheck.Test.fail_reportf "other numbers after %s" (show step);
    model
  in
  let model =
    { now = 0.; entries = []; hits = 0; misses = 0; evictions = 0; expirations = 0 }
  in
  ignore (List.fold_left check model steps);
  true

let test =
  let print = QCheck.Print.(pair int (list show)) and shrink = QCheck.Shrink.(pair nil list) in
  QCheck.Test.make ~count:2000 ~name:"as a list" (QCheck.make steps ~print ~shrink) agrees

let () = Alcotest.run "Cache QCheck" [ "one caller", [ QCheck_alcotest.to_alcotest test ] ]
