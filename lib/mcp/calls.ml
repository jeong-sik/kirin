type call = { id : Jsonrpc.id; cancel : unit Eio.Promise.u }

(* Whoever takes a call out of the list resolves its promise, so nobody does it
   twice. *)
type t = { lock : Mutex.t; mutable running : call list }

let create () = { lock = Mutex.create (); running = [] }

let take t chosen =
  Mutex.protect t.lock (fun () ->
    let taken, others = List.partition chosen t.running in
    t.running <- others;
    taken)

let run t id fn =
  let cancelled, cancel = Eio.Promise.create () in
  let call = { id; cancel } in
  Mutex.protect t.lock (fun () -> t.running <- call :: t.running);
  Fun.protect
    ~finally:(fun () -> ignore (take t (fun other -> other == call) : call list))
    (fun () ->
      Eio.Fiber.first
        (fun () -> Some (fn ()))
        (fun () -> Eio.Promise.await cancelled; None))

let cancel_those t chosen =
  List.iter (fun call -> Eio.Promise.resolve call.cancel ()) (take t chosen)

let cancel t params =
  Option.bind (List.assoc_opt "requestId" params) Jsonrpc.id_of
  |> Option.iter (fun id -> cancel_those t (fun call -> call.id = id))

let cancel_all t = cancel_those t (fun _ -> true)
