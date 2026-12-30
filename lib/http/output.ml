type failure = Stalled | Lost of exn | Interrupted

exception Failed of failure

let pp_failure ppf = function
  | Stalled -> Format.pp_print_string ppf "the client took no data for too long"
  | Lost exn -> Format.fprintf ppf "the connection was lost: %s" (Printexc.to_string exn)
  | Interrupted -> Format.pp_print_string ppf "an earlier send was cancelled halfway"

let () =
  Printexc.register_printer (function
    | Failed failure -> Some (Format.asprintf "Kirin_http.Output.Failed (%a)" pp_failure failure)
    | _ -> None)

let slice_size = 64 * 1024
let slices () = Slices.create ~size:slice_size

type t = {
  sink : Eio.Flow.sink_ty Eio.Resource.t;
  timers : Timers.t;
  slices : Slices.t;
  load : Load.t option;
  limit : float;
  lock : Eio.Mutex.t;
  mutable failure : failure option;
  mutable sent : int;  (* bytes *)
}

let create ~timers ~slices ?load ~limit sink =
  {
    sink = (sink :> Eio.Flow.sink_ty Eio.Resource.t);
    timers;
    slices;
    load;
    limit;
    lock = Eio.Mutex.create ();
    failure = None;
    sent = 0;
  }

let failure t = t.failure
let sent t = t.sent

(* Runs one step on the connection, and remembers how it failed.

   A step that is cancelled does not always raise [Cancelled]. TLS keeps the text that it has
   encrypted, and returns as if the connection had taken it. And when the connection breaks
   in the same moment, the [posix] backend of Eio raises that. *)
let attempt t fn =
  let fail failure =
    t.failure <- Some failure;
    raise (Failed failure)
  in
  let step _ =
    let result = fn t.sink in
    result, Eio.Fiber.is_cancelled ()
  in
  match Timers.within ~shrinks:true t.timers t.limit step with
  | Ok (_, true) when not (Eio.Fiber.is_cancelled ()) -> fail Stalled
  | Ok (result, _) -> result
  | Error `Timeout -> fail Stalled
  | exception exn ->
    Eio.Fiber.check ();
    fail (Lost exn)

let write_some t sink buffers =
  let n = Eio.Flow.single_write sink buffers in
  t.sent <- t.sent + n;
  n

let rec write_all t sink buffer =
  let n = write_some t sink [ buffer ] in
  if n < Cstruct.length buffer then write_all t sink (Cstruct.shift buffer n)

(* When this returns, the connection has taken all of [buffer]. *)
let hand_over t buffer =
  attempt t (fun sink -> write_all t sink buffer);
  Eio.Fiber.check ()

(* Joins the pieces in [slice], and hands it over whenever it is full. *)
let send_through t slice pieces =
  let size = Cstruct.length slice and used = ref 0 in
  let hand_over_slice () =
    hand_over t (Cstruct.sub slice 0 !used);
    used := 0
  in
  let rec put piece from =
    let left = String.length piece - from in
    if left > 0 then begin
      if !used = size then hand_over_slice ();
      let n = min left (size - !used) in
      Cstruct.blit_from_string piece from slice !used n;
      used := !used + n;
      put piece (from + n)
    end
  in
  List.iter (fun piece -> put piece 0) pieces;
  if !used > 0 then hand_over_slice ()

let locked t fn =
  Eio.Mutex.use_ro t.lock (fun () ->
    Option.iter (fun failure -> raise (Failed failure)) t.failure;
    fn ())

(* [fn slice], after which nothing can follow if it was cancelled. *)
let with_slice t ~room fn =
  locked t (fun () ->
    Slices.lend t.slices ~room (fun slice ->
      try fn slice
      with exn when Option.is_none t.failure ->
        t.failure <- Some Interrupted;
        raise exn))

let while_sent t texts fn =
  match t.load with
  | Some load -> Load.while_sent load texts fn
  | None -> fn ()

let while_kept t texts fn =
  match t.load with
  | Some load -> Load.while_kept load texts fn
  | None -> fn ()

let send t pieces =
  (* The slices belong to a domain. *)
  Timers.check_domain t.timers;
  let room = List.fold_left (fun sum piece -> sum + String.length piece) 0 pieces in
  while_sent t pieces (fun () -> with_slice t ~room (fun slice -> send_through t slice pieces))

let send_slice t ~room fill =
  with_slice t ~room (fun slice ->
    match fill slice with
    | 0 -> ()
    | used -> hand_over t (Cstruct.sub slice 0 used))

let write t buffers = locked t (fun () -> attempt t (fun sink -> write_some t sink buffers))
