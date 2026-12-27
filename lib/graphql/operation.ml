let prepare (schema : _ Schema.t) ~introspection ~variables (operation : Document.operation) =
  Refusal.catch (fun () ->
    let variables = Variables.read schema.shape operation.variables variables in
    let selections = Validation.check schema.shape ~introspection variables operation in
    Execution.prepare schema operation.kind selections)

let answer schema limits ~introspection ~context (asked : Asked.t) =
  let { Asked.document; operation_name; variables } = asked in
  let prepared =
    Result.bind (Document.read limits ?operation_name document)
      (prepare schema ~introspection ~variables)
  in
  match prepared with
  | Error (refusal : Refusal.t) -> Error.answer refusal.error
  | Ok (Execution.Once run) -> Execution.to_json (run (context ()))
  | Ok (Again_and_again _) ->
    Error.answer
      (Error.make ~code:"BAD_REQUEST"
         "A subscription has many answers, and here is room for only one")
