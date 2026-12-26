module Head = Kirin_http.Head

let cut = Log_text.cut ~at:Log_text.max_from_client
let meth meth = cut (Http.Method.to_string meth)

let whole_path (head : Head.t) =
  match head.target with
  | Resource target -> target.path ^ Option.fold target.query ~none:"" ~some:(fun q -> "?" ^ q)
  | Whole_server -> "*"

let path head = cut (whole_path head)
let line meth path = cut (Http.Method.to_string meth ^ " " ^ path)

let line_of_head = function
  | None -> "a request that could not be read"
  | Some (head : Head.t) -> line head.meth (whole_path head)
