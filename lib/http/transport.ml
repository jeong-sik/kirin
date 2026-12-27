type shared = {
  for_request : peer:Eio.Net.Sockaddr.stream -> (Application.t -> unit) -> unit;
  limits : Limits.t;
  load : Load.t;
  timers : Timers.t;
  slices : Slices.t;
  date : Date.clock;
  leaving : unit Eio.Promise.t;
  mutable is_finishing : bool;
  (* What to call when the server stops, for the connections that would go on
     as they are. *)
  to_tell : (unit -> unit) Lwt_dllist.t;
}

(* A limit ends up to a tick late. A tenth is not much for the shortest one,
   and nobody notices a second. *)
let tick_for limits =
  let shortest = 0.01 and longest = 1. in
  Float.min longest (Float.max shortest (Limits.shortest_time limits /. 10.))

(* The less room there is for responses that wait, the less time has a client that takes
   none. What remains is enough for one that reads at all.

   From one look to the next the time gets shorter by half at most. So who has waited the
   longest has to go first, and what that gives back may be enough for all others. *)
let shrink_by { Limits.write; close; _ } load =
  let time = ref write in
  let shrink () =
    let wanted = write -. (Load.pressure load *. Float.max 0. (write -. close)) in
    time := Float.max wanted (!time /. 2.);
    write -. !time
  in
  (* Who says that there is no limit means it. *)
  if write = infinity then Fun.const 0. else shrink

let share ~sw ~limits ~load ~leaving ~clock ~mono_clock for_request =
  {
    for_request;
    limits;
    load;
    timers =
      Timers.create ~sw ~tick:(tick_for limits) ~shrink_by:(shrink_by limits load) mono_clock;
    slices = Output.slices ();
    date = Date.clock clock;
    leaving;
    is_finishing = false;
    to_tell = Lwt_dllist.create ();
  }

let finish shared =
  shared.is_finishing <- true;
  Lwt_dllist.iter_l (fun tell -> tell ()) shared.to_tell

(* This looks at the promise that handlers can look at too: a fiber that passed the
   news on would run some time after a handler that has it already. *)
let ends_soon shared = shared.is_finishing || Eio.Promise.is_resolved shared.leaving

let told_to_stop shared tell fn =
  if shared.is_finishing then tell ();
  let place = Lwt_dllist.add_r tell shared.to_tell in
  Fun.protect ~finally:(fun () -> Lwt_dllist.remove place) fn

type t = {
  shared : shared;
  sw : Eio.Switch.t;
  peer : Eio.Net.Sockaddr.stream;
  is_secure : bool;
  flow : Eio.Flow.two_way_ty Eio.Resource.t;
  input : Input.t;
  output : Output.t;
}

let create shared ~sw ~peer ~is_secure flow =
  let { limits; load; timers; slices; _ } = shared in
  let flow = (flow :> Eio.Flow.two_way_ty Eio.Resource.t) in
  {
    shared;
    sw;
    peer;
    is_secure;
    flow;
    input = Input.create ~max_size:limits.head_size flow;
    output = Output.create ~timers ~slices ~load ~limit:limits.write flow;
  }

let await_first_byte { shared; input; _ } ~is_first =
  let { timers; limits; _ } = shared in
  let first_byte limit =
    (* The first request of a new connection is probably on its way. *)
    let stop_waiting () =
      if is_first then Timers.set limit limits.close else Timers.expire limit
    in
    told_to_stop shared stop_waiting (fun () -> Input.ensure input 1)
  in
  Input.length input > 0
  ||
  match Timers.within timers limits.idle first_byte with
  | Ok () -> true
  | Error `Timeout | (exception End_of_file) -> false

(* With TLS that means to send something, and the client may take nothing any more. *)
let shutdown { shared = { timers; limits; _ }; flow; _ } how =
  match Timers.within timers limits.close (fun _ -> Eio.Flow.shutdown flow how) with
  | Ok () | Error `Timeout -> ()

let linger ({ shared = { timers; limits; _ }; input; _ } as t) =
  let rec drop_everything () =
    Input.consume input (Input.length input);
    Input.ensure input 1;
    drop_everything ()
  in
  match
    Timers.within timers limits.close (fun _ ->
      shutdown t `Send;
      drop_everything ())
  with
  | Ok () | Error `Timeout -> ()
  | exception (End_of_file | Eio.Io _) -> ()
