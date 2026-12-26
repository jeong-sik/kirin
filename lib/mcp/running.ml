module Hub = Kirin.Hub

type message = Progress of Yojson.Safe.t | Last of Yojson.Safe.t | Cancelled

type t = {
  id : Jsonrpc.id;
  token : Jsonrpc.id option;
  highest : Call.progress Atomic.t;  (* of all reports so far *)
  news : unit Hub.subscription;  (* there is a higher one than before *)
  reply : Jsonrpc.reply option Eio.Promise.or_exn;
  mutable reached : float;  (* what the client knows *)
}

let no_report = { Call.value = neg_infinity; total = None; message = [] }

(* The protocol wants every report to say more than the one before. So a report
   counts when it is made, and not when the client gets it: several fibers and
   domains can report at the same time. JSON has no number for what is not
   finite. *)
let rec becomes_highest highest (report : Call.progress) =
  let before = Atomic.get highest in
  Float.is_finite report.value
  && report.value > before.Call.value
  && (Atomic.compare_and_set highest before report || becomes_highest highest report)

let start ~fork id params work =
  let token = Revision.progress_token params in
  let hub = Hub.create ~keep:1 () in
  let news = Hub.subscribe hub in
  let highest = Atomic.make no_report in
  let report =
    match token with
    | Some _ -> fun report -> if becomes_highest highest report then Hub.publish hub ()
    | None -> ignore
  in
  let reply = fork (fun () -> Fun.protect ~finally:(fun () -> Hub.close hub) (fun () -> work ~report)) in
  { id; token; highest; news; reply; reached = neg_infinity }

let notification token { Call.value; total; message } =
  let total =
    match total with Some total when Float.is_finite total -> [ ("total", `Float total) ] | Some _ | None -> []
  in
  Jsonrpc.notification "notifications/progress"
    ([ ("progressToken", (token : Jsonrpc.id :> Yojson.Safe.t)); ("progress", `Float value) ]
     @ total @ message)

(* What the client does not know yet. *)
let newer t =
  let report = Atomic.get t.highest in
  match t.token with
  | Some token when report.Call.value > t.reached ->
    t.reached <- report.value;
    Some (notification token report)
  | Some _ | None -> None

(* It looks for a report before it waits. The news of one may have gone to a
   [next] that was cancelled then. *)
let rec next t =
  match newer t with
  | Some report -> Progress report
  | None -> (
    match Hub.next t.news with
    | Message () | Missed _ -> next t
    | Closed -> (
      match Eio.Promise.await_exn t.reply with
      | Some reply -> Last (Jsonrpc.response t.id reply)
      | None -> Cancelled))

let rec pass_on t send = function
  | Progress json -> send json; pass_on t send (next t)
  | Last json -> send json
  | Cancelled -> ()
