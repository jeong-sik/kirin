module Hx = Kirin_htmx

let item =
  Kirin.Schema.(
    let+ name = field "name" (string ~min_length:1 ~max_length:40 ())
    and+ amount = field "amount" (int ~minimum:1 ~maximum:99 ()) in
    { Items.name; amount })

(* An item, or the form to show again. A form with too many fields is not from here, and is read
   as an empty one. *)
let read_item req =
  let typed = Result.value (Kirin.form_body req) ~default:[] in
  let text name = Option.value (List.assoc_opt name typed) ~default:"" in
  Kirin.Schema.decode_pairs item typed
  |> Result.map_error (fun errors -> { Views.name = text "name"; amount = text "amount"; errors })

(* The part with the list for htmx, and the page with it for everybody else. *)
let show ?status ?(new_item = Views.empty_fields) ?edited items req =
  Hx.respond ?status ~layout:Views.page (Views.list ?edited ~new_item (Items.all items)) req

(* The browser asks for the list next. So does htmx, and nothing is sent again when somebody
   loads the page again. *)
let show_list_next () = Kirin.redirect ~status:`See_other "/"

let add items req =
  match read_item req with
  | Ok item -> Items.add items item; show_list_next ()
  | Error new_item -> show ~status:`Unprocessable_entity ~new_item items req

let edit items req =
  let id = Kirin.param "id" req in
  match Items.find items id with
  | Some item -> show ~edited:(id, Views.fields_of item) items req
  | None -> Kirin.not_found ()

let save items req =
  let id = Kirin.param "id" req in
  match read_item req with
  | Ok item -> Items.change items id item; show_list_next ()
  | Error fields -> show ~status:`Unprocessable_entity ~edited:(id, fields) items req

let delete items req =
  Items.delete items (Kirin.param "id" req);
  show_list_next ()

let app () =
  let items = Items.create () in
  Kirin.security_headers ~csp:Views.content_security_policy
  @@ Kirin.Cross_origin.protect
  @@ Kirin.router
       [ Kirin.get "/" (show items);
         Kirin.post "/items" (add items);
         Kirin.get "/items/:id/edit" (edit items);
         Kirin.post "/items/:id" (save items);
         Kirin.post "/items/:id/delete" (delete items) ]
