(* The domain that owns the calls runs one of them, and never both. *)
type call = {
  begins : unit -> unit;  (* in a fiber of its own *)
  refuse : unit -> unit;
}

type t = {
  thread : int;  (* the one of the event loop. No thread of any domain has the same. *)
  lock : Mutex.t;  (* for the next two *)
  waiting : call Queue.t;
  mutable is_gone : bool;
  more : Eio.Condition.t;
}

exception Gone

let () =
  Printexc.register_printer (function
    | Gone -> Some "Kirin.Owner.Gone: nobody is there any more to run the function"
    | _ -> None)

(* The domain alone does not say enough: another thread of it can run in between any two
   steps of its fibers. *)
let this_thread () = Thread.id (Thread.self ())
let is_here t = this_thread () = t.thread

(* Whether somebody will begin it or refuse it. *)
let add t call =
  let is_taken =
    Mutex.protect t.lock (fun () ->
      if not t.is_gone then Queue.add call t.waiting;
      not t.is_gone)
  in
  if is_taken then Eio.Condition.broadcast t.more;
  is_taken

(* All that wait, and at least one. *)
let next t =
  Eio.Condition.loop_no_mutex t.more (fun () ->
    Mutex.protect t.lock (fun () ->
      if Queue.is_empty t.waiting then None
      else begin
        let calls = Queue.create () in
        Queue.transfer t.waiting calls;
        Some calls
      end))

(* A switch that is at its end starts no fiber, and does not say so. *)
let begin_in ~sw { begins; refuse } =
  if Option.is_none (Eio.Switch.get_error sw) then Eio.Fiber.fork ~sw begins else refuse ()

(* One call for each turn would not do: when a fiber of this domain computes for 10 ms at a
   time, that would be a hundred calls in a second. With more than that the line gets longer
   and longer, until nobody waits any more for the call whose turn it is. *)
let rec serve t ~sw =
  Queue.iter (begin_in ~sw) (next t);
  (* Other domains can send calls without end. The fibers of this one have their turn too. *)
  Eio.Fiber.yield ();
  serve t ~sw

let leave t =
  let left =
    Mutex.protect t.lock (fun () ->
      t.is_gone <- true;
      let left = List.of_seq (Queue.to_seq t.waiting) in
      Queue.clear t.waiting;
      left)
  in
  List.iter (fun { refuse; _ } -> refuse ()) left

let create () =
  {
    thread = this_thread ();
    lock = Mutex.create ();
    waiting = Queue.create ();
    is_gone = false;
    more = Eio.Condition.create ();
  }

let serve_until_the_end_of ~sw t =
  Eio.Fiber.fork_daemon ~sw (fun () ->
    Fun.protect (fun () -> serve t ~sw) ~finally:(fun () -> leave t))

let here ~sw =
  (* Without this check there would be a [t] that nobody serves. *)
  Eio.Switch.check sw;
  let t = create () in
  serve_until_the_end_of ~sw t;
  t

let with_here fn =
  let t = create () and is_over, end_it = Eio.Promise.create () in
  let serve () =
    Eio.Cancel.protect @@ fun () ->
    Eio.Switch.run ~name:"calls" @@ fun sw ->
    serve_until_the_end_of ~sw t;
    Eio.Promise.await is_over
  in
  let use () = Fun.protect (fun () -> fn t) ~finally:(Eio.Promise.resolve end_it) in
  snd (Eio.Fiber.pair serve use)

type 'a state =
  | Waiting of (unit -> 'a)
  | Running
  | Taken_back  (* it never runs *)

(* A function for the domain of some [t]. *)
type 'a work = {
  state : 'a state Atomic.t;
  outcome : 'a Eio.Promise.or_exn;
  set_outcome : ('a, exn) result Eio.Promise.u;
  (* That of the exception in [outcome]. It is there before the outcome is. *)
  mutable backtrace : Printexc.raw_backtrace option;
  (* Of the function while it runs. Only the domain where it runs uses this field. *)
  mutable context : Eio.Cancel.t option;
}

let work fn =
  let outcome, set_outcome = Eio.Promise.create () in
  { state = Atomic.make (Waiting fn); outcome; set_outcome; backtrace = None; context = None }

(* The function, for the first who asks. From then on nobody keeps it: with a handler it has
   the whole body of a request, and a call that was taken back stays in the line for a while. *)
let leaves_the_line work ~as_:state =
  match Atomic.get work.state with
  | Waiting fn as waiting when Atomic.compare_and_set work.state waiting state -> Some fn
  | Waiting _ | Running | Taken_back -> None

(* Whether it was in time. *)
let take_back work = Option.is_some (leaves_the_line work ~as_:Taken_back)

let refuse work =
  let is_in_time = take_back work in
  if is_in_time then Eio.Promise.resolve work.set_outcome (Error Gone);
  is_in_time

let begins work () =
  let run fn =
    let outcome =
      match
        Eio.Cancel.sub (fun own ->
          work.context <- Some own;
          fn ())
      with
      | value -> Ok value
      (* This fiber itself is cancelled: the switch of the domain ends with an error. *)
      | exception Eio.Cancel.Cancelled _ when Eio.Fiber.is_cancelled () -> Error Gone
      | exception exn ->
        work.backtrace <- Some (Printexc.get_raw_backtrace ());
        Error exn
    in
    work.context <- None;
    Eio.Promise.resolve work.set_outcome outcome
  in
  Option.iter run (leaves_the_line work ~as_:Running)

let call_of work = { begins = begins work; refuse = (fun () -> ignore (refuse work : bool)) }

(* What the function sees as the reason when its caller is cancelled. *)
exception Caller_cancelled

(* When nobody takes this call any more, what runs there is cancelled already. *)
let cancel t work =
  let begins () = Option.iter (fun own -> Eio.Cancel.cancel own Caller_cancelled) work.context in
  ignore (add t { begins; refuse = ignore } : bool)

let result work = function
  | Ok value -> value
  | Error exn -> (
      match work.backtrace with
      | Some backtrace -> Printexc.raise_with_backtrace exn backtrace
      | None -> raise exn)

(* The end of what the domain of [t] does. *)
let await t work =
  match Eio.Promise.await work.outcome with
  | outcome -> result work outcome
  | exception exn -> (
      let backtrace = Printexc.get_raw_backtrace () in
      let is_cancelled () = Printexc.raise_with_backtrace exn backtrace in
      if take_back work then is_cancelled ()
      else begin
        (* It may use what belongs to the caller, so the caller cannot go on before it has
           ended. *)
        cancel t work;
        match Eio.Cancel.protect (fun () -> Eio.Promise.await work.outcome) with
        | Error (Eio.Cancel.Cancelled _ | Gone) -> is_cancelled ()
        (* What it has done is done, as if the caller had called it here. *)
        | (Ok _ | Error _) as outcome -> result work outcome
      end)

(* [fn], for which all that is known here is known in every fiber. *)
let carried fn = Provided.carried (Span.carried (Exchange.carried fn))

let call_there t fn =
  (* A thread without an event loop cannot wait. It hears so before anything is done. *)
  Eio.Fiber.check ();
  let work = work (carried fn) in
  let call = call_of work in
  if not (add t call) then call.refuse ();
  await t work

let run t fn = if is_here t then fn () else call_there t fn

let send t fn =
  if is_here t then fn () else ignore (add t { begins = fn; refuse = ignore } : bool)

let start ~sw t fn ~held_by hold =
  if not (is_here t) then
    invalid_arg "Kirin: this belongs to the handler, and is called in another domain than its own";
  let work = work fn in
  let give_up () = if not (refuse work) then cancel t work in
  let ask () =
    let is_held = ref false in
    hold (fun () -> is_held := true; await t work);
    if not !is_held then give_up ()
  in
  (* It asks first, and does not wait for the answer. *)
  if add held_by { begins = carried ask; refuse = give_up } then begin
    begin_in ~sw (call_of work);
    Some work.outcome
  end
  else None
