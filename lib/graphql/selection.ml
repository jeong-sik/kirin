type t =
  | Field of field
  | On of { objects : Shape.Name_set.t; below : t list }

and field = {
  key : string;
  name : string;
  arguments : (string * Input.value) list;
  below : t list;
}

let fields_of name selections =
  let below = Hashtbl.create 16 in
  (* The first field of each key, the last one first. *)
  let rec add firsts = function
    | Field field ->
      let known = Hashtbl.find_opt below field.key in
      Hashtbl.replace below field.key (field.below :: Option.value known ~default:[]);
      if Option.is_none known then field :: firsts else firsts
    | On { objects; below = selections } ->
      if Shape.Name_set.mem name objects then List.fold_left add firsts selections else firsts
  in
  let firsts = List.fold_left add [] selections in
  List.rev_map
    (fun field -> { field with below = List.concat (List.rev (Hashtbl.find below field.key)) })
    firsts

let rec wants selections = function
  | [] -> true
  | name :: rest as path ->
    List.exists
      (function
        | Field field -> String.equal field.name name && wants field.below rest
        | On { below; _ } -> wants below path)
      selections
