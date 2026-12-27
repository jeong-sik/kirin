type t = {
  message : string;
  extensions : (string * Yojson.Safe.t) list;
}

let code_name = "code"

let make ?code ?(extensions = []) message =
  let extensions =
    match code with
    | None -> extensions
    | Some code -> (code_name, `String code) :: List.remove_assoc code_name extensions
  in
  { message; extensions }

let internal = make ~code:"INTERNAL_SERVER_ERROR" "Internal server error"

type path = step list
and step = Key of string | Index of int

let json_of_step : step -> Yojson.Safe.t = function
  | Key key -> `String key
  | Index index -> `Int index

let to_json ?path { message; extensions } : Yojson.Safe.t =
  let path =
    match path with
    | None -> []
    | Some steps -> [ ("path", `List (List.rev_map json_of_step steps)) ]
  in
  let extensions =
    match extensions with
    | [] -> []
    | _ :: _ -> [ ("extensions", `Assoc extensions) ]
  in
  `Assoc ((("message", `String message) :: path) @ extensions)

let answer ?path error : Yojson.Safe.t = `Assoc [ ("errors", `List [ to_json ?path error ]) ]
