module Html = Kirin.Html
module Swap = Swap
module Request = Request
module Response = Response

let hx name = Html.attribute ("hx-" ^ name)

(* htmx runs a text that begins with [js:] as a program. This begins with a brace. *)
let json_object fields = Yojson.Safe.to_string (`Assoc fields)

(* {1 A page and its parts} *)

(* Vary is for the cache of the browser. Others know a response by its address only. *)
let depends_on_request response =
  Kirin.Response.add_header "vary" Request.vary response
  |> Kirin.Cache_control.(set private_no_cache)

let respond ?status ~layout part req =
  depends_on_request
    (if Request.wants_fragment req then Kirin.fragment ?status part
     else Kirin.page ?status (layout part))

let redirect address req =
  depends_on_request
    (if Request.wants_fragment req then
       (* htmx gives the address to the browser, which would run a script in it. *)
       Kirin.empty `No_content
       |> Kirin.Response.set_header "HX-Redirect" (Ascii.address (Kirin.Url.block_script address))
     else Kirin.redirect ~status:`See_other address)

let response_handling = "responseHandling"

(* The rules of htmx 2, and one more: https://htmx.org/docs/#response-handling *)
let shown_answers : Yojson.Safe.t =
  let answer code ~swap others =
    `Assoc ([ ("code", `String code); ("swap", `Bool swap) ] @ others)
  in
  `List
    [ answer "204" ~swap:false [];
      answer "[23].." ~swap:true [];
      answer "[45].." ~swap:false [ ("error", `Bool true) ];
      answer "422" ~swap:true [] ]

let config ?(settings = []) () =
  let settings =
    if List.mem_assoc response_handling settings then settings
    else (response_handling, shown_answers) :: settings
  in
  Html.(meta [ a_name "htmx-config"; a_content (json_object settings) ])

(* {1 Requests} *)

let get = hx "get"
let post = hx "post"
let put = hx "put"
let patch = hx "patch"
let delete = hx "delete"
let trigger = hx "trigger"
let boost on = hx "boost" (string_of_bool on)
let include_ = hx "include"
let vals fields = hx "vals" (json_object fields)

let headers fields =
  let field (name, value) = Printf.sprintf "%S:%S" name value in
  hx "headers" ("{" ^ String.concat "," (List.map field fields) ^ "}")

let confirm = hx "confirm"
let prompt = hx "prompt"
let indicator = hx "indicator"
let disabled_elt = hx "disabled-elt"
let sync = hx "sync"

(* {1 Answers} *)

let target = hx "target"
let swap ?modifiers style = hx "swap" (Swap.to_string ?modifiers style)
let select = hx "select"

let swap_oob ?target part =
  let style = Swap.to_string (part :> Swap.t) in
  hx "swap-oob" (match target with None -> style | Some selector -> style ^ " " ^ selector)

let in_history name (which : [ `Requested | `Unchanged | `Address of string ]) =
  hx name
    (match which with `Requested -> "true" | `Unchanged -> "false" | `Address address -> address)

let push_url = in_history "push-url"
let replace_url = in_history "replace-url"
let preserve = hx "preserve" "true"

(* {1 Scripts} *)

let on event program =
  if String.exists (function 'A' .. 'Z' -> true | _ -> false) event then
    invalid_arg (Printf.sprintf "Kirin_htmx.on: the capital letters of %s would be lost" event);
  hx ("on:" ^ event) program
