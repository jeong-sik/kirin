exception Wrong of Schema.Error.t list

let () =
  Printexc.register_printer (function
    | Wrong errors ->
      let line error =
        let name = String.concat "." error.Schema.Error.path in
        Printf.sprintf "\n  %s %s" name (Schema.Error.message error)
      in
      Some ("Settings in the environment are missing or wrong:" ^ String.concat "" (List.map line errors))
    | _ -> None)

(* "NAME=value". The value can have one more "=". *)
let pair text =
  match String.index_opt text '=' with
  | Some i -> (String.sub text 0 i, String.sub text (i + 1) (String.length text - i - 1))
  | None -> (text, "")

let from_environment fields =
  let pairs = List.map pair (Array.to_list (Unix.environment ())) in
  match Schema.decode_pairs fields pairs with
  | Ok settings -> settings
  | Error errors -> raise (Wrong errors)
