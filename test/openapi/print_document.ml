(* For the JSON Schema of OpenAPI, which knows nothing of Kirin: see ci.yml. *)

let () = print_endline (Yojson.Safe.pretty_to_string Openapi_routes.document)
