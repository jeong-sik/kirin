let set = Kirin.Response.set_header

let set_json field value = set field (Kirin.Json.for_header value)

(* {1 With an answer} *)

let events field response =
  match Kirin.Response.header field response with
  | None -> []
  | Some text -> (
    match Kirin.Json.parse text with
    | Ok (`Assoc events) -> events
    | Ok _ | Error _ ->
      invalid_arg (Printf.sprintf "Kirin_htmx.Response.trigger: %s has %S already" field text))

let trigger ?after ?(detail = []) event response =
  let field =
    match after with
    | None -> "HX-Trigger"
    | Some `Swap -> "HX-Trigger-After-Settle"
    | Some `Settle -> "HX-Trigger-After-Settle"
  in
  let others = List.remove_assoc event (events field response) in
  set_json field (`Assoc (others @ [ (event, `Assoc detail) ])) response

let in_history field = function
  | `Unchanged -> set field "false"
  | `Address address -> set field (Ascii.address address)

let push_url which = in_history "HX-Push-Url" which
let replace_url which = in_history "HX-Replace-Url" which
let retarget selector = set "HX-Retarget" (Ascii.selector selector)
let reswap ?modifiers style = set "HX-Reswap" (Swap.to_string ?modifiers style)
let reselect selector = set "HX-Reselect" (Ascii.selector selector)

(* {1 Instead of an answer} *)

let nothing = Kirin.empty `No_content

let location ~target ?swap address =
  let place = [ ("path", `String address); ("target", `String target) ] in
  let swap =
    match swap with None -> [] | Some style -> [ ("swap", `String (Swap.to_string style)) ]
  in
  set_json "HX-Location" (`Assoc (place @ swap)) nothing

let refresh = set "HX-Refresh" "true" nothing
