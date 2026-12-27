module Schema = Kirin.Schema

type t = { id : int; text : string; is_done : bool; added_by : string }

(* {1 What somebody can say}

   The form of the page, the API and the tools read with the same two. So a rule stands here
   once, and holds everywhere. *)

let longest_text = 200
let id = Schema.(field "id" (int ~minimum:1 ()))

let text =
  Schema.(
    field "text" ~description:"What has to be done"
      (string ~min_length:1 ~max_length:longest_text ()))

(* {1 What programs get} *)

let schema =
  Schema.(
    named "Task"
      (obj
         (let+ id = id
          and+ text = text
          and+ is_done = field "is_done" bool
          and+ added_by = field "added_by" (string ()) in
          { id; text; is_done; added_by })))

let to_json { id; text; is_done; added_by } =
  `Assoc
    [ ("id", `Int id); ("text", `String text); ("is_done", `Bool is_done);
      ("added_by", `String added_by) ]
