module Input = Kirin_http.Input

(* Bytes that arrive in pieces. *)

module Pieces = struct
  type t = { mutable pieces : string list; mutable taken : int  (* of the first *) }

  let read_methods = []

  let rec single_read t dst =
    match t.pieces with
    | [] -> raise End_of_file
    | piece :: rest when t.taken = String.length piece ->
      t.pieces <- rest;
      t.taken <- 0;
      single_read t dst
    | piece :: _ ->
      let n = min (String.length piece - t.taken) (Cstruct.length dst) in
      Cstruct.blit_from_string piece t.taken dst 0 n;
      t.taken <- t.taken + n;
      n
end

let pieces_ops = Eio.Flow.Pi.source (module Pieces)

(* A connection on which these strings arrive, one with every read, and which
   then ends. *)
let pieces l = Eio.Resource.T ({ Pieces.pieces = l; taken = 0 }, pieces_ops)

(* As large as the buffer of a connection may grow in these tests. *)
let max_size = 2048

let reader ?(max_size = max_size) l = Input.create ~initial_size:16 ~max_size (pieces l)

(* A connection on which bytes arrive when the test says so. *)
module Scripted = struct
  type t = {
    events : [ `Bytes of string | `End | `Reset ] Eio.Stream.t;
    mutable reads : int;  (* begun so far *)
    mutable cancelled : int;
  }

  let read_methods = []

  let single_read t dst =
    t.reads <- t.reads + 1;
    match Eio.Stream.take t.events with
    | `Bytes s ->
      Cstruct.blit_from_string s 0 dst 0 (String.length s);
      String.length s
    | `End -> raise End_of_file
    | `Reset -> raise (Eio.Net.err (Connection_reset Eio_mock.Simulated_failure))
    | exception (Eio.Cancel.Cancelled _ as exn) ->
      t.cancelled <- t.cancelled + 1;
      raise exn

end

let scripted_ops = Eio.Flow.Pi.source (module Scripted)
let scripted () = { Scripted.events = Eio.Stream.create max_int; reads = 0; cancelled = 0 }
let source (t : Scripted.t) = Eio.Resource.T (t, scripted_ops)
let arrives (t : Scripted.t) s = Eio.Stream.add t.events (`Bytes s)

(* Lets every other fiber run until it waits for something. *)
let settle () = for _ = 1 to 10 do Eio.Fiber.yield () done

(* Runs [fn] until it waits, and cancels it there. *)
let interrupt fn =
  Eio.Fiber.first (fun () -> fn (); Alcotest.fail "it did not wait") settle

(* [s] cut at the positions in [cuts], which may repeat or lie outside. *)
let split cuts s =
  let length = String.length s in
  let cuts = List.sort_uniq compare (List.filter (fun c -> c > 0 && c < length) cuts) in
  let rec go start = function
    | [] -> [ String.sub s start (length - start) ]
    | cut :: rest -> String.sub s start (cut - start) :: go cut rest
  in
  go 0 cuts

(* What nobody has consumed, up to the end of the connection. *)
let rest r =
  let out = Buffer.create 100 in
  let rec go () =
    match Input.ensure r 1 with
    | () ->
      Buffer.add_string out (Cstruct.to_string (Input.peek r));
      Input.consume r (Input.length r);
      go ()
    | exception End_of_file -> Buffer.contents out
  in
  go ()

(* Generators *)

let one_of l = QCheck2.Gen.(oneof (List.map pure l))

(* [unusual] once in [n + 1] times. *)
let mostly n usual ~unusual =
  QCheck2.Gen.(int_range 0 n >>= fun i -> if i = 0 then unusual else usual)
