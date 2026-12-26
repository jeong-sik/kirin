type item = { name : string; amount : int }
type t = { mutex : Mutex.t; mutable last_id : int; mutable items : (string * item) list }

let create () = { mutex = Mutex.create (); last_id = 0; items = [] }
let all t = Mutex.protect t.mutex (fun () -> t.items)
let find t id = List.assoc_opt id (all t)

let add t item =
  Mutex.protect t.mutex (fun () ->
    t.last_id <- List.length t.items + 1;
    t.items <- t.items @ [ (string_of_int t.last_id, item) ])

let change t id item =
  let changed (other, old) = (other, if String.equal other id then item else old) in
  Mutex.protect t.mutex (fun () -> t.items <- List.map changed t.items)

let delete t id = Mutex.protect t.mutex (fun () -> t.items <- List.remove_assoc id t.items)
