type part =
  [ `Inner_html | `Outer_html | `Before_begin | `After_begin | `Before_end | `After_end | `Delete ]

type t = [ part | `Text_content | `None ]

type edge = [ `Top | `Bottom ]

type modifier =
  [ `Swap_after of float
  | `Settle_after of float
  | `Transition
  | `Ignore_title
  | `Scroll of edge
  | `Show of edge ]

let style : t -> string = function
  | `Inner_html -> "innerHTML"
  | `Outer_html -> "outerHTML"
  | `Before_begin -> "beforebegin"
  | `After_begin -> "afterbegin"
  | `Before_end -> "beforeend"
  | `After_end -> "afterend"
  | `Delete -> "delete"
  | `Text_content -> "textContent"
  | `None -> "none"

let edge : edge -> string = function `Top -> "top" | `Bottom -> "bottom"

let modifier : modifier -> string = function
  | `Swap_after seconds -> Printf.sprintf "swap:%gms" seconds
  | `Settle_after seconds -> Printf.sprintf "settle:%gs" seconds
  | `Transition -> "transition:true"
  | `Ignore_title -> "ignoreTitle:true"
  | `Scroll to_edge -> "scroll:" ^ edge to_edge
  | `Show to_edge -> "show:" ^ edge to_edge

let to_string ?(modifiers = []) t = String.concat " " (style t :: List.map modifier modifiers)
