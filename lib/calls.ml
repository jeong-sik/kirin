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
  ends_with : Eio.Switch.t option;  (* None: with the function of [with_here] *)
}

exception Gone

(* Why one domain cancels what another one runs. *)
type why =
  | Caller_cancelled
  | Not_held

(* The function sees it as the reason. *)
exception Let_go of why

let () =
  Printexc.register_printer (function
    | Gone -> Some "Kirin.Owner.Gone: nobody is there any more to run the function"
    | Let_go Caller_cancelled -> Some "the one who waits for it is cancelled"
    | Let_go Not_held -> Some "nobody waits for it"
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

let create ends_with =
  {
    thread = this_thread ();
    lock = Mutex.create ();
    waiting = Queue.create ();
    is_gone = false;
    more = Eio.Condition.create ();
    ends_with;
  }

let serve_until_the_end_of ~sw t =
  Eio.Fiber.fork_daemon ~sw (fun () ->
    Fun.protect (fun () -> serve t ~sw) ~finally:(fun () -> leave t))

let here ~sw =
  (* Without this check there would be a [t] that nobody serves. *)
  Eio.Switch.check sw;
  let t = create (Some sw) in
  serve_until_the_end_of ~sw t;
  t

let with_here fn =
  let t = create None and is_over, end_it = Eio.Promise.create () in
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
  | Refused  (* it never runs *)

(* A function that one domain runs, and another one waits for. *)
type 'a work = {
  state : 'a state Atomic.t;
  outcome : 'a Eio.Promise.or_exn;
  set_outcome : ('a, exn) result Eio.Promise.u;
  (* That of the exception in [outcome]. It is there before the outcome is. *)
  mutable backtrace : Printexc.raw_backtrace option;
  (* Only the domain where the function runs uses these two. *)
  mutable context : Eio.Cancel.t option;  (* that of the function, while it runs *)
  mutable cancelled : why option;  (* when the other domain wanted that *)
}

let work state =
  let outcome, set_outcome = Eio.Promise.create () in
  {
    state = Atomic.make state;
    outcome;
    set_outcome;
    backtrace = None;
    context = None;
    cancelled = None;
  }

(* The function, for the first who asks. From then on nobody keeps it: with a handler it has
   the whole body of a request, and a call that was taken back stays in the line for a while. *)
let leaves_the_line work ~as_:state =
  match Atomic.get work.state with
  | Waiting fn as waiting when Atomic.compare_and_set work.state waiting state -> Some fn
  | Waiting _ | Running | Refused -> None

(* Whether it was in time. *)
let refuse work =
  let is_in_time = Option.is_some (leaves_the_line work ~as_:Refused) in
  if is_in_time then Eio.Promise.resolve_error work.set_outcome Gone;
  is_in_time

(* Runs it in this fiber. *)
let outcome_of work fn =
  let outcome =
    match
      Eio.Cancel.sub (fun own ->
        work.context <- Some own;
        fn ())
    with
    | value -> Ok value
    | exception exn ->
      work.backtrace <- Some (Printexc.get_raw_backtrace ());
      Error exn
  in
  work.context <- None;
  outcome

(* The same in a fiber that is only there for this. *)
let carry_out work fn =
  Eio.Promise.resolve work.set_outcome
    (match outcome_of work fn with
     (* This fiber itself is cancelled: the switch of the domain ends with an error. *)
     | Error (Eio.Cancel.Cancelled _) when Eio.Fiber.is_cancelled () -> Error Gone
     | outcome -> outcome)

let raise_again work exn =
  match work.backtrace with
  | Some backtrace -> Printexc.raise_with_backtrace exn backtrace
  | None -> raise exn

(* When nobody takes this call any more, what runs there is cancelled already. *)
let cancel t work why =
  let begins () =
    Option.iter
      (fun own ->
        work.cancelled <- Some why;
        Eio.Cancel.cancel own (Let_go why))
      work.context
  in
  ignore (add t { begins; refuse = ignore } : bool)

(* When the one who waits is cancelled, then so is the function. It may use what belongs to
   whoever waits, so nobody goes on before it has ended. [why] knows what the reason of the one
   means for the other. *)
let await_outcome t work ~why =
  match Eio.Promise.await work.outcome with
  | outcome -> outcome
  | exception Eio.Cancel.Cancelled reason ->
    if not (refuse work) then cancel t work (why reason);
    Eio.Cancel.protect (fun () -> Eio.Promise.await work.outcome)

(* [fn], for which all that is known here is known in every fiber. *)
let carried fn = Provided.carried (Span.carried (Exchange.carried fn))

(* -- With a result ---------------------------------------------------------- *)

let apart t fn =
  (* A thread without an event loop cannot wait, and a caller that is cancelled does not.
     They hear so before anything is done. *)
  Eio.Fiber.check ();
  let work = work (Waiting fn) in
  let refuse () = ignore (refuse work : bool) in
  let begins () = Option.iter (carry_out work) (leaves_the_line work ~as_:Running) in
  if not (add t { begins; refuse }) then refuse ();
  match await_outcome t work ~why:(fun _ -> Caller_cancelled) with
  (* What it has done is done, also for a caller that is cancelled, as if that one had called
     it here. *)
  | Ok value -> value
  | Error exn ->
    (match exn with
     (* When the caller is cancelled, these two only follow from that. *)
     | Eio.Cancel.Cancelled _ | Gone -> Eio.Fiber.check ()
     | _ -> ());
    raise_again work exn

let run t fn = if is_here t then fn () else apart t (carried fn)

let send t fn = ignore (add t { begins = fn; refuse = ignore } : bool)

(* -- Without waiting ---------------------------------------------------------- *)

let check_here t =
  if not (is_here t) then
    invalid_arg "Kirin: this belongs to the handler, and is called in another domain than its own"

(* Whether [held_by] is there to hear of [work], which runs here. *)
let ask t work ~held_by ~wait hold =
  let let_go () = cancel t work Not_held in
  let begins () =
    let is_held = ref false in
    hold (fun () -> is_held := true; wait ());
    if not !is_held then let_go ()
  in
  add held_by { begins = carried begins; refuse = let_go }

(* Why a fiber is cancelled that waits in the domain of [t], for one of another domain. *)
let why_let_go t reason =
  match reason, t.ends_with with
  (* Somebody has waited for this one too. So the reason comes from there. *)
  | Let_go why, _ -> why
  | _, Some sw when Option.is_some (Eio.Switch.get_error sw) -> Not_held
  | _, (Some _ | None) -> Caller_cancelled

let let_them_begin t =
  let have_begun, set_have_begun = Eio.Promise.create () in
  let pass () = Eio.Promise.resolve set_have_begun () in
  if add t { begins = pass; refuse = pass } then Eio.Promise.await have_begun

let start ~sw t fn ~held_by hold =
  check_here t;
  let work = work Running in
  let wait () =
    ignore (await_outcome t work ~why:(why_let_go held_by) : (_, exn) result);
    (* The last thing that [fn] has done may be to start another function. That one has to be
       held before this one is let go: a server that stops waits for nothing else. *)
    let_them_begin held_by
  in
  (* On a switch that is at its end no fiber would begin. *)
  if Option.is_none (Eio.Switch.get_error sw) && ask t work ~held_by ~wait hold then begin
    Eio.Fiber.fork ~sw (fun () -> carry_out work fn);
    Some work.outcome
  end
  else None

let stay t fn ~held_by hold =
  check_here t;
  let work = work Running in
  let wait () =
    ignore (await_outcome t work ~why:(why_let_go held_by) : (unit, exn) result)
  in
  if not (ask t work ~held_by ~wait hold) then raise Gone;
  let outcome = outcome_of work fn in
  Eio.Promise.resolve_ok work.set_outcome ();
  match outcome, work.cancelled with
  | Ok value, _ -> Some value
  (* When this fiber itself is cancelled, that comes first. *)
  | Error _, Some Caller_cancelled when not (Eio.Fiber.is_cancelled ()) -> None
  | Error _, Some Not_held when not (Eio.Fiber.is_cancelled ()) -> raise Gone
  | Error exn, (Some _ | None) -> raise_again work exn
