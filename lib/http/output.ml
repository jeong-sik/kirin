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

type slices = Cstruct.t Stack.t

let slices () = Stack.create ()
let slice_size = 64 * 1024

(* Slices that wait for their next use. A client that reads slowly keeps one
   for a while, so there can be many at a time; they are not all kept. *)
let max_spare_slices = 16

let with_slice slices fn =
  let slice =
    match Stack.pop_opt slices with
    | Some slice -> slice
    | None -> Cstruct.create_unsafe slice_size
  in
  Fun.protect
    (fun () -> fn slice)
    ~finally:(fun () -> if Stack.length slices < max_spare_slices then Stack.push slice slices)

type t = {
  sink : Eio.Flow.sink_ty Eio.Resource.t;
  timers : Timers.t;
  slices : slices;
  limit : float;
  lock : Eio.Mutex.t;
  mutable failure : failure option;
  mutable sent : int;  (* bytes *)
}

let create ~timers ~slices ~limit sink =
  {
    sink = (sink :> Eio.Flow.sink_ty Eio.Resource.t);
    timers;
    slices;
    limit;
    lock = Eio.Mutex.create ();
    failure = None;
    sent = 0;
  }

let failure t = t.failure
let sent t = t.sent

(* Runs one step on the connection, and remembers how it failed. *)
let attempt t fn =
  let fail failure =
    t.failure <- Some failure;
    raise (Failed failure)
  in
  match Timers.within t.timers t.limit (fun _ -> fn t.sink) with
  | Ok result -> result
  | Error `Timeout -> fail Stalled
  | exception exn when Eio.Fiber.is_cancelled () -> raise exn
  | exception exn -> fail (Lost exn)

let write_some t sink buffers =
  let n = Eio.Flow.single_write sink buffers in
  t.sent <- t.sent + n;
  n

let rec write_all t sink buffer =
  let n = write_some t sink [ buffer ] in
  if n < Cstruct.length buffer then write_all t sink (Cstruct.shift buffer n)

(* Joins the pieces in [slice], and hands it over whenever it is full. *)
let send_through t slice pieces =
  let used = ref 0 in
  let hand_over () =
    attempt t (fun sink -> write_all t sink (Cstruct.sub slice 0 !used));
    used := 0
  in
  let rec put piece from =
    let left = String.length piece - from in
    if left > 0 then begin
      if !used = slice_size then hand_over ();
      let n = min left (slice_size - !used) in
      Cstruct.blit_from_string piece from slice !used n;
      used := !used + n;
      put piece (from + n)
    end
  in
  List.iter (fun piece -> put piece 0) pieces;
  if !used > 0 then hand_over ()

let locked t fn =
  Eio.Mutex.use_ro t.lock (fun () ->
    Option.iter (fun failure -> raise (Failed failure)) t.failure;
    fn ())

let send t pieces =
  locked t (fun () ->
    with_slice t.slices (fun slice ->
      try send_through t slice pieces
      with exn when Option.is_none t.failure ->
        t.failure <- Some Interrupted;
        raise exn))

let write t buffers = locked t (fun () -> attempt t (fun sink -> write_some t sink buffers))
