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

let add t call =
  let is_taken =
    Mutex.protect t.lock (fun () ->
      if not t.is_gone then Queue.add call t.waiting;
      not t.is_gone)
  in
  if is_taken then Eio.Condition.broadcast t.more else call.refuse ()

let next t =
  Eio.Condition.loop_no_mutex t.more (fun () ->
    Mutex.protect t.lock (fun () -> Queue.take_opt t.waiting))

let rec serve t ~sw =
  let { begins; refuse } = next t in
  (* A switch that is at its end starts no fiber, and does not say so. *)
  if Option.is_none (Eio.Switch.get_error sw) then Eio.Fiber.fork ~sw begins else refuse ();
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

type state =
  | Waiting
  | Running
  | Taken_back  (* it never runs *)

type 'a outcome =
  | Returned of 'a
  | Raised of exn * Printexc.raw_backtrace
  | Has_gone

let result = function
  | Returned value -> value
  | Raised (exn, backtrace) -> Printexc.raise_with_backtrace exn backtrace
  | Has_gone -> raise Gone

(* What the function sees as the reason when its caller is cancelled. *)
exception Caller_cancelled

let call_there t fn =
  (* A thread without an event loop cannot wait. It hears so before anything is done. *)
  Eio.Fiber.check ();
  let fn = Provided.carried (Span.carried (Exchange.carried fn)) in
  let state = Atomic.make Waiting in
  let goes_on_to next = Atomic.compare_and_set state Waiting next in
  let outcome, set_outcome = Eio.Promise.create () in
  (* Of the function while it runs. Only the domain of [t] uses it. *)
  let context = ref None in
  let begins () =
    if goes_on_to Running then begin
      let outcome =
        match
          Eio.Cancel.sub (fun own ->
            context := Some own;
            fn ())
        with
        | value -> Returned value
        (* This fiber itself is cancelled: the switch of [t] ends with an error. *)
        | exception Eio.Cancel.Cancelled _ when Eio.Fiber.is_cancelled () -> Has_gone
        | exception exn -> Raised (exn, Printexc.get_raw_backtrace ())
      in
      context := None;
      Eio.Promise.resolve set_outcome outcome
    end
  in
  let refuse () = if goes_on_to Taken_back then Eio.Promise.resolve set_outcome Has_gone in
  let cancel () = Option.iter (fun own -> Eio.Cancel.cancel own Caller_cancelled) !context in
  add t { begins; refuse };
  match Eio.Promise.await outcome with
  | outcome -> result outcome
  | exception exn -> (
      let backtrace = Printexc.get_raw_backtrace () in
      let is_cancelled () = Printexc.raise_with_backtrace exn backtrace in
      if goes_on_to Taken_back then is_cancelled ()
      else begin
        (* It may use what belongs to the caller, so the caller cannot go on before it has
           ended. When nobody takes this call any more, it is cancelled already. *)
        add t { begins = cancel; refuse = ignore };
        match Eio.Cancel.protect (fun () -> Eio.Promise.await outcome) with
        | Raised (Eio.Cancel.Cancelled _, _) | Has_gone -> is_cancelled ()
        (* What it has done is done, as if the caller had called it here. *)
        | (Returned _ | Raised _) as outcome -> result outcome
      end)

let run t fn = if is_here t then fn () else call_there t fn
