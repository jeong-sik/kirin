type t = {
  mutable id : string;
  mutable client : Ip.t option;
  mutable route : string option;
  mutable refused : string option;
}

let make client = { id = Random_id.long (); client; route = None; refused = None }
let key : t Eio.Fiber.key = Eio.Fiber.create_key ()
let inside t fn = Eio.Fiber.with_binding key t fn

let current () =
  match Eio.Fiber.get key with
  | t -> t
  | exception Effect.Unhandled _ -> None

let carried fn =
  match current () with
  | None -> fn
  | Some t -> fun () -> inside t fn

let refused t why =
  Option.iter (fun t -> t.refused <- Some (Log_text.cut ~at:Log_text.max_from_client why)) t

let max_id_length = 128

let may_be_id text =
  let is_allowed = function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' -> true
    | '-' | '_' | '.' | ':' | ';' | '=' | '/' | '+' | '@' -> true
    | _ -> false
  in
  text <> "" && String.length text <= max_id_length && String.for_all is_allowed text
