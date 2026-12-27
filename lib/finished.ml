type ending = Kirin_http.Application.ending =
  | Whole
  | Cut
  | Stalled
  | Client_left
  | Stopped

let ending_to_string = function
  | Whole -> "whole"
  | Cut -> "cut"
  | Stalled -> "stalled"
  | Client_left -> "client_left"
  | Stopped -> "stopped"

type t = {
  id : string;
  client : Ip.t option;
  head : Kirin_http.Head.t option;
  route : string option;
  status : Http.Status.t option;
  refused : string option;
  sent : int;
  seconds : float;
  ending : ending;
}

let duration seconds =
  if seconds < 1. then Printf.sprintf "%.1fms" (seconds *. 1e3)
  else Printf.sprintf "%.1fs" seconds

let what_went_wrong = function
  | Whole -> ""
  | Cut -> ", cut short"
  | Stalled -> ", the client did not take it"
  | Client_left -> ", the client left"
  | Stopped -> ", the server stopped"

let to_string { client; head; status; refused; sent; seconds; ending; id = _; route = _ } =
  let or_nothing text = Option.fold ~none:"" ~some:text in
  Printf.sprintf "%s %s %s %dB%s%s%s"
    (Asked_for.line_of_head head)
    (Option.fold status ~none:"-" ~some:(fun s -> string_of_int (Http.Status.to_int s)))
    (duration seconds) sent
    (or_nothing (fun client -> " " ^ Ip.to_string client) client)
    (what_went_wrong ending)
    (or_nothing (fun why -> ": " ^ why) refused)

(* Nobody needs the digits behind that. *)
let to_microseconds seconds = Float.round (seconds *. 1e6) /. 1e6

let fields { client; head; route; status; refused; sent; seconds; ending; id = _ } =
  let text name = Option.map (fun text -> (name, `String text)) in
  List.filter_map Fun.id
    [
      text "method" (Option.map (fun head -> Asked_for.meth head.Kirin_http.Head.meth) head);
      text "path" (Option.map Asked_for.path head);
      text "protocol" (Option.map (fun head -> "HTTP/" ^ Asked_for.version head) head);
      text "route" route;
      Option.map (fun status -> ("status", `Int (Http.Status.to_int status))) status;
      Some ("seconds", `Float (to_microseconds seconds));
      Some ("sent", `Int sent);
      text "client" (Option.map Ip.to_string client);
      Some ("ending", `String (ending_to_string ending));
      text "refused" refused;
    ]
