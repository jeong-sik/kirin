type reason =
  | Unreadable
  | No_operation
  | Invalid
  | Bad_variables
  | Broken

type t = { reason : reason; error : Error.t }

exception Refused of t

(* The names that Apollo Server has given to them: clients know these. *)
let code_of = function
  | Unreadable -> "GRAPHQL_PARSE_FAILED"
  | No_operation -> "OPERATION_RESOLUTION_FAILURE"
  | Invalid -> "GRAPHQL_VALIDATION_FAILED"
  | Bad_variables -> "BAD_USER_INPUT"
  | Broken -> "INTERNAL_SERVER_ERROR"

let refuse reason format =
  Printf.ksprintf
    (fun message ->
      raise_notrace (Refused { reason; error = Error.make ~code:(code_of reason) message }))
    format

let broken () = raise_notrace (Refused { reason = Broken; error = Error.internal })

let catch check =
  match check () with
  | value -> Ok value
  | exception Refused refusal -> Error refusal
