(* A browser reads each byte of a field as one letter, so letters that are not in ASCII have
   to be written as escapes. *)

let set = Kirin.set_header
let set_json field value = set field (Kirin.Json.for_header value)

(* https://www.w3.org/TR/css-syntax-3/#consume-escaped-code-point *)
let set_selector field selector =
  let written = Buffer.create (String.length selector) in
  let rec from i =
    if i < String.length selector then begin
      let decoded = String.get_utf_8_uchar selector i in
      if selector.[i] < '\128' then Buffer.add_char written selector.[i]
      else Printf.bprintf written "\\%x " (Uchar.to_int (Uchar.utf_decode_uchar decoded));
      from (i + Uchar.utf_decode_length decoded)
    end
  in
  from 0;
  set field (Buffer.contents written)

(* {1 With an answer} *)

let events field response =
  match Kirin.Response.header field response with
  | None -> []
  | Some text -> (
    (* It is from here, so it is no deeper than what the program has given. *)
    match Kirin.Json.parse ~max_depth:max_int text with
    | Ok (`Assoc events) -> events
    | Ok _ | Error _ ->
      invalid_arg (Printf.sprintf "Kirin_htmx.Response.trigger: %s has %S already" field text))

let trigger ?after ?(detail = []) event response =
  let field =
    match after with
    | None -> "HX-Trigger"
    | Some `Swap -> "HX-Trigger-After-Swap"
    | Some `Settle -> "HX-Trigger-After-Settle"
  in
  let others = List.remove_assoc event (events field response) in
  set_json field (`Assoc (others @ [ (event, `Assoc detail) ])) response

let in_history field = function
  | `Unchanged -> set field "false"
  | `Address address -> set field (Kirin.Url.ascii address)

let push_url which = in_history "HX-Push-Url" which
let replace_url which = in_history "HX-Replace-Url" which
let retarget selector = set_selector "HX-Retarget" selector
let reswap ?modifiers style = set "HX-Reswap" (Swap.to_string ?modifiers style)
let reselect selector = set_selector "HX-Reselect" selector

(* {1 Instead of an answer} *)

let nothing = Kirin.empty `No_content

let location ~target ?swap address =
  let place = [ ("path", `String address); ("target", `String target) ] in
  let swap =
    match swap with None -> [] | Some style -> [ ("swap", `String (Swap.to_string style)) ]
  in
  set_json "HX-Location" (`Assoc (place @ swap)) nothing

let refresh = set "HX-Refresh" "true" nothing
