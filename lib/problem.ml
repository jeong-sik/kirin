type t = {
  kind : string option;
  title : string option;
  detail : string option;
  members : (string * Yojson.Safe.t) list;
}

let type_name = "type"
let title_name = "title"
let status_name = "status"
let detail_name = "detail"

let make ?kind ?title ?detail ?(members = []) () =
  List.iter
    (fun (name, _) ->
      if List.mem name [ type_name; title_name; status_name; detail_name ] then
        invalid_arg (Printf.sprintf "Kirin.Problem.make: the member %S is there anyway" name))
    members;
  { kind; title; detail; members }

let title ~status t =
  match t.title, Kirin_http.Reason_phrase.of_status status with
  | Some title, _ | None, Some title -> title
  | None, None -> "Error"

let json_type = "application/problem+json"

let to_json ~status t : Yojson.Safe.t =
  let text name value = (name, `String value) in
  `Assoc
    (List.concat
       [
         Option.to_list (Option.map (text type_name) t.kind);
         [ text title_name (title ~status t); (status_name, `Int (Http.Status.to_int status)) ];
         Option.to_list (Option.map (text detail_name) t.detail);
         t.members;
       ])

let to_html ~status t =
  let heading =
    Html_text.escape (Printf.sprintf "%d %s" (Http.Status.to_int status) (title ~status t))
  in
  let detail =
    match t.detail with
    | None -> ""
    | Some detail -> Printf.sprintf "<p>%s</p>\n" (Html_text.escape detail)
  in
  Printf.sprintf
    {|<!DOCTYPE html>
<html lang="en">
<meta charset="utf-8">
<meta name="viewport" content="width=device-width">
<title>%s</title>
<h1>%s</h1>
%s</html>
|}
    heading heading detail

(* The weight of a media type: the most specific range that has it decides
   (RFC 9110, 12.5.1). *)
let weight ranges ~of_type ~subtype =
  let of_range range = List.assoc_opt range ranges in
  match of_range (of_type ^ "/" ^ subtype), of_range (of_type ^ "/*"), of_range "*/*" with
  | Some weight, _, _ | None, Some weight, _ | None, None, Some weight -> weight
  | None, None, None -> 0

let without_parameters media_type =
  match String.index_opt media_type ';' with
  | Some end_ -> String.sub media_type 0 end_
  | None -> media_type

let prefers_html accept =
  let ranges =
    List.map
      (fun (range, weight) -> (String.lowercase_ascii (without_parameters range), weight))
      (Weighted_list.parse accept)
  in
  let json subtype = weight ranges ~of_type:"application" ~subtype in
  weight ranges ~of_type:"text" ~subtype:"html" > max (json "json") (json "problem+json")
