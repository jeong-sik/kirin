type binding = Binding : 'a Eio.Fiber.key * 'a -> binding

(* The newest one first. *)
let all : binding list Eio.Fiber.key = Eio.Fiber.create_key ()
let here () = Option.value (Eio.Fiber.get all) ~default:[]

let inside key value fn =
  Eio.Fiber.with_binding all (Binding (key, value) :: here ()) (fun () ->
    Eio.Fiber.with_binding key value fn)

let carried fn =
  match here () with
  | [] -> fn
  | bindings ->
    (* The newest one goes around [fn] first, so it is the one that counts. *)
    let around fn (Binding (key, value)) () = Eio.Fiber.with_binding key value fn in
    let fn = List.fold_left around fn bindings in
    fun () -> Eio.Fiber.with_binding all bindings fn
