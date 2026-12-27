let says_true name req = Kirin.Request.header name req = Some "true"

let htmx_field = "HX-Request"
let boosted_field = "HX-Boosted"
let history_restore_field = "HX-History-Restore-Request"

let is_htmx = says_true htmx_field
let is_boosted = says_true boosted_field
let is_history_restore = says_true history_restore_field
let wants_fragment req = is_htmx req && not (is_boosted req || is_history_restore req)
let vary = String.concat ", " [ htmx_field; boosted_field; history_restore_field ]

let of_latin_1 bytes =
  let text = Buffer.create (String.length bytes) in
  String.iter (fun byte -> Buffer.add_utf_8_uchar text (Uchar.of_char byte)) bytes;
  Buffer.contents text

(* A form writes a text like [encodeURIComponent], but for the spaces. So a plus is no
   space here, and cannot be there: it is escaped. *)
let of_uri_component value =
  match Kirin.Urlencoded.fields ("=" ^ value) () with
  | Seq.Cons ((_, text), _) -> text
  | Seq.Nil -> ""

(* A browser writes each letter of a field as one byte, and refuses letters that are not in
   Latin-1. Then htmx encodes the value and says so in another field:
   https://github.com/bigskysoftware/htmx/blob/v2.0.11/src/htmx.js, safelySetHeaderValue *)
let text name req =
  let decode = if says_true (name ^ "-URI-AutoEncoded") req then of_uri_component else of_latin_1 in
  Option.map decode (Kirin.Request.header name req)

let target = text "HX-Target"
let trigger = text "HX-Trigger"
let trigger_name = text "HX-Trigger-Name"
let prompt = text "HX-Prompt"
let current_url = Kirin.Request.header "HX-Current-URL"
