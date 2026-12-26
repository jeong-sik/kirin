module Hub = Kirin.Hub

type message = Progress of Yojson.Safe.t | Last of Yojson.Safe.t | Cancelled

type t = {
  id : Jsonrpc.id;
  token : Jsonrpc.id option;
  reports : Call.progress Hub.subscription;
  reply : Jsonrpc.reply option Eio.Promise.or_exn;
  mutable reached : float;  (* what the client knows *)
}

let start ~fork ~principal id params work =
  let token = Revision.progress_token params in
  let hub = Hub.create ~keep:1 () in
  let reports = Hub.subscribe hub in
  let report = if Option.is_some token then Hub.publish hub else ignore in
  let reply =
    fork (fun () -> Fun.protect ~finally:(fun () -> Hub.close hub) (fun () -> work { Call.principal; report }))
  in
  { id; token; reports; reply; reached = neg_infinity }

let notification token { Call.value; total; message } =
  let total =
    match total with Some total when Float.is_finite total -> [ ("total", `Float total) ] | Some _ | None -> []
  in
  Jsonrpc.notification "notifications/progress"
    ([ ("progressToken", (token : Jsonrpc.id :> Yojson.Safe.t)); ("progress", `Float value) ]
     @ total @ Content.optional "message" message)

(* The protocol wants every report to say more than the one before. *)
let rec next t =
  match Hub.next t.reports, t.token with
  | Message report, Some token when report.value > t.reached && Float.is_finite report.value ->
    t.reached <- report.value;
    Progress (notification token report)
  | (Message _ | Missed _), _ -> next t
  | Closed, _ ->
    (match Eio.Promise.await_exn t.reply with
     | Some reply -> Last (Jsonrpc.response t.id reply)
     | None -> Cancelled)

let rec pass_on t send = function
  | Progress json -> send json; pass_on t send (next t)
  | Last json -> send json
  | Cancelled -> ()
