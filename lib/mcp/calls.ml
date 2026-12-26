(* A client should not use an id twice at the same time, but nothing stops it. So
   there can be several calls for a key. *)
type 'client t = {
  lock : Mutex.t;
  running : ('client * Jsonrpc.id, unit Eio.Promise.u list) Hashtbl.t;
}

let create () = { lock = Mutex.create (); running = Hashtbl.create 16 }

(* Takes the chosen calls out of the table. Whoever takes one out resolves its
   promise, so nobody does it twice. *)
let take t key chosen =
  Mutex.protect t.lock (fun () ->
    let calls = Option.value (Hashtbl.find_opt t.running key) ~default:[] in
    let taken, others = List.partition chosen calls in
    (match others with
     | [] -> Hashtbl.remove t.running key
     | _ :: _ -> Hashtbl.replace t.running key others);
    taken)

let add t key cancel =
  Mutex.protect t.lock (fun () ->
    let others = Option.value (Hashtbl.find_opt t.running key) ~default:[] in
    Hashtbl.replace t.running key (cancel :: others))

let run t client id fn =
  let key = (client, id) in
  let cancelled, cancel = Eio.Promise.create () in
  add t key cancel;
  Fun.protect
    ~finally:(fun () -> ignore (take t key (fun other -> other == cancel) : unit Eio.Promise.u list))
    (fun () ->
      Eio.Fiber.first
        (fun () -> Some (fn ()))
        (fun () -> Eio.Promise.await cancelled; None))

let cancel t client params =
  match Option.bind (List.assoc_opt "requestId" params) Jsonrpc.id_of with
  | None -> ()
  | Some id ->
    List.iter (fun cancel -> Eio.Promise.resolve cancel ()) (take t (client, id) (fun _ -> true))
