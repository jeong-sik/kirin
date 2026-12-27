type t = Skip | Include

let all = [ Skip; Include ]
let name = function Skip -> "skip" | Include -> "include"

let doc = function
  | Skip -> "Leaves this out of the answer when \"if\" is true."
  | Include -> "Leaves this out of the answer when \"if\" is false."

let of_name given = List.find_opt (fun directive -> String.equal (name directive) given) all
let condition () = Input.[ arg "if" ~typ:(non_null bool) ]
let arguments = Shape.arguments_of (condition ())

let leaves_out directive given =
  let leaves_out condition =
    match directive with
    | Skip -> condition
    | Include -> not condition
  in
  Result.map (fun apply -> apply leaves_out) (Input.read_all (condition ()) given)
