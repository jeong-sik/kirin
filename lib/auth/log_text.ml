module Error = Kirin.Schema.Error

let schema_errors errors =
  List.map (fun error -> String.concat " " [ String.concat "." error.Error.path; Error.message error ]) errors
  |> String.concat ", "
