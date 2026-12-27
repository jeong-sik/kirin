type verdict = Go_on | Not_modified | Failed

type versions = Any | One_of of Etag.t list

(* What a list of tags asks for. An empty list is not the same as no list. *)
let versions headers name =
  match Http.Header.get_multi headers name with
  | [] -> None
  | [ value ] when String.trim value = "*" -> Some Any
  | values -> Some (One_of (List.concat_map Etag.parse_list values))

let is_known headers =
  match versions headers "if-none-match" with
  | Some (One_of tags) -> fun etag -> List.exists (Etag.equal_weak etag) tags
  | Some Any | None -> Fun.const false

let date headers name =
  match Http.Header.get_multi headers name with
  | [ value ] -> Kirin_http.Date.parse (String.trim value)
  | [] | _ :: _ :: _ -> None

let reads : Http.Method.t -> bool = function
  | `GET | `HEAD -> true
  | `POST | `PUT | `PATCH | `DELETE | `OPTIONS | `TRACE | `CONNECT | `Other _ -> false

let check ?etag ?last_modified (meth : Http.Method.t) headers =
  let is_current ~equal = function
    | Any -> Option.is_some etag || Option.is_some last_modified
    | One_of tags ->
      Option.fold etag ~none:false ~some:(fun current -> List.exists (equal current) tags)
  in
  (* [None] when the client sent no date, or there is none to compare it with.
     Dates in header fields have whole seconds. *)
  let unchanged_since name =
    match last_modified, date headers name with
    | Some changed, Some date -> Some (Float.floor changed <= date)
    | None, (Some _ | None) | Some _, None -> None
  in
  let reads = reads meth in
  let is_expected =
    match versions headers "if-match" with
    | Some versions -> is_current ~equal:Etag.equal_strong versions
    | None -> Option.value (unchanged_since "if-unmodified-since") ~default:true
  in
  let is_known =
    match versions headers "if-none-match" with
    | Some versions -> is_current ~equal:Etag.equal_weak versions
    | None -> reads && Option.value (unchanged_since "if-modified-since") ~default:false
  in
  match meth with
  | `OPTIONS | `TRACE | `CONNECT -> Go_on
  | `GET | `HEAD | `POST | `PUT | `PATCH | `DELETE | `Other _ ->
    if not is_expected then Failed
    else if not is_known then Go_on
    else if reads then Not_modified
    else Failed
