(* What the tests of this package have in common. *)

module G = Kirin_graphql

let to_text json = Yojson.Safe.to_string json

(* An expected answer can have spaces and several lines. The order of its fields counts. *)
let compact text = to_text (Yojson.Safe.from_string text)
let check_json name expected json = Alcotest.(check string) name (compact expected) (to_text json)
let quoted text = to_text (`String text)

(* The parts of an expected answer. *)

let data text = Printf.sprintf {|{"data":%s}|} text

let error ?path ?code message =
  let optional name = Option.fold ~none:"" ~some:(Printf.sprintf {|,"%s":%s|} name) in
  let extensions = Option.map (fun code -> Printf.sprintf {|{"code":%s}|} (quoted code)) code in
  Printf.sprintf {|{"message":%s%s%s}|} (quoted message) (optional "path" path)
    (optional "extensions" extensions)

(* What the client gets for an exception. *)
let internal path = error "Internal server error" ~path ~code:"INTERNAL_SERVER_ERROR"

let partial errors text =
  Printf.sprintf {|{"errors":[%s],"data":%s}|} (String.concat "," errors) text

let refusal code message = Printf.sprintf {|{"errors":[%s]}|} (error message ~code)
let invalid = refusal "GRAPHQL_VALIDATION_FAILED"

(* The variables of a request, as text. *)
let variables text =
  match Yojson.Safe.from_string text with
  | `Assoc variables -> variables
  | _ -> Alcotest.failf "no variables: %s" text

let execute ?limits ?given ?operation_name schema document =
  G.execute schema document ~ctx:() ?limits ?operation_name
    ?variables:(Option.map variables given)

let check_answer ?limits ?given ?operation_name schema name document expected =
  check_json name expected (execute ?limits ?given ?operation_name schema document)

(* What the log has got meanwhile, without what it says about anything else. *)
let messages_of fn =
  List.filter_map
    (fun (entry : Kirin.Logger.entry) ->
      if String.starts_with ~prefix:"GraphQL: " entry.message then Some entry.message else None)
    (Test_served.entries_of fn)

(* For a query string. *)
let encode text =
  String.concat ""
    (List.map (fun c -> Printf.sprintf "%%%02X" (Char.code c)) (List.of_seq (String.to_seq text)))

let repeat n text = String.concat "" (List.init n (fun _ -> text))
let case name f = Alcotest.test_case name `Quick f
