type key = Key : 'a Eio.Fiber.key -> key

let all : key list Eio.Fiber.key = Eio.Fiber.create_key ()
let here () = Option.value (Eio.Fiber.get all) ~default:[]

let inside key value fn =
  Eio.Fiber.with_binding all (Key key :: here ()) (fun () -> Eio.Fiber.with_binding key value fn)

let carried fn =
  match here () with
  | [] -> fn
  | keys ->
    (* What they are now: the application can bind them again for a part of its work. *)
    let around fn (Key key) =
      match Eio.Fiber.get key with
      | Some value -> fun () -> Eio.Fiber.with_binding key value fn
      | None -> fun () -> Eio.Fiber.without_binding key fn
    in
    let fn = List.fold_left around fn keys in
    fun () -> Eio.Fiber.with_binding all keys fn
