module Output = Kirin_http.Output
module Slices = Kirin_http.Slices

let kib = 1024

(* The memory that a buffer is a part of. *)
let size { Cstruct.buffer; _ } = Bigarray.Array1.dim buffer
let is_same { Cstruct.buffer = one; _ } { Cstruct.buffer = other; _ } = one == other

let sizes () =
  let check ~largest cases =
    let slices = Slices.create ~size:largest in
    List.iter
      (fun (room, expected) ->
        Alcotest.(check int)
          (Fmt.str "room for %d of at most %d bytes" room largest)
          expected
          (Slices.lend slices ~room Cstruct.length))
      cases
  in
  check ~largest:(64 * kib)
    [
      0, 4 * kib; 1, 4 * kib; 4 * kib, 4 * kib; (4 * kib) + 1, 16 * kib; 16 * kib, 16 * kib;
      (16 * kib) + 1, 64 * kib; 64 * kib, 64 * kib; 10_000 * kib, 64 * kib;
    ];
  (* Four records of TLS. *)
  let four_records = (64 * kib) + 256 in
  check ~largest:four_records [ 16 * kib, 16 * kib; 64 * kib, four_records ];
  check ~largest:100 [ 1, 100; 1000, 100 ]

(* [n] buffers that are in use at the same time. *)
let rec together slices ~room n =
  if n = 0 then []
  else Slices.lend slices ~room (fun buffer -> buffer :: together slices ~room (n - 1))

let used_again buffers ~before =
  List.length (List.filter (fun buffer -> List.exists (is_same buffer) before) buffers)

(* So many are kept: 256 clients can get a short text at the same time, and 64 any other. *)
let kept = [ 100, 256; 10 * kib, 64; 64 * kib, 64 ]

let used_again_after_use () =
  let slices = Slices.create ~size:(64 * kib) in
  List.iter
    (fun (room, kept) ->
      let before = together slices ~room kept in
      Alcotest.(check int)
        (Fmt.str "of %d with room for %d bytes" kept room)
        kept
        (used_again (together slices ~room kept) ~before))
    kept

(* A thousand clients that were slow for a moment do not cost their memory for ever. *)
let not_all_are_kept () =
  let slices = Slices.create ~size:(64 * kib) in
  List.iter
    (fun (room, kept) ->
      let before = together slices ~room 1000 in
      Alcotest.(check int)
        (Fmt.str "of 1000 with room for %d bytes" room)
        kept
        (used_again (together slices ~room 1000) ~before))
    kept

let after_an_exception () =
  let slices = Slices.create ~size:(64 * kib) in
  let lent = ref [] in
  (match Slices.lend slices ~room:1 (fun buffer -> lent := [ buffer ]; raise Exit) with
   | () -> Alcotest.fail "no exception"
   | exception Exit -> ());
  Alcotest.(check int) "it is back" 1 (used_again (together slices ~room:1 1) ~before:!lent)

(* Takes everything, and writes down from how large a buffer how much came. *)
module Client = struct
  type t = (int * int) list ref

  let single_write t buffers =
    List.iter (fun buffer -> t := (size buffer, Cstruct.length buffer) :: !t) buffers;
    Cstruct.lenv buffers

  let copy t ~src = Eio.Flow.Pi.simple_copy ~single_write t ~src
end

let what_a_send_takes () =
  Test_timers.with_timers @@ fun ~now:_ ~sleep:_ timers ->
  let writes = ref [] in
  let client = Eio.Resource.T (writes, Eio.Flow.Pi.sink (module Client)) in
  let output = Output.create ~timers ~slices:(Output.slices ()) ~limit:10. client in
  let check name pieces expected =
    writes := [];
    Output.send output pieces;
    Alcotest.(check (list (pair int int))) name expected (List.rev !writes)
  in
  check "a head and a short text" [ "head"; "text" ] [ 4 * kib, 8 ];
  check "together a bit more" [ "head"; String.make (4 * kib) 'x' ] [ 16 * kib, (4 * kib) + 4 ];
  check "a long text" [ "head"; String.make (100 * kib) 'x' ]
    [ 64 * kib, 64 * kib; 64 * kib, (36 * kib) + 4 ];
  check "nothing" [ ""; "" ] []

let case name fn = Alcotest.test_case name `Quick fn

let tests =
  [
    case "sizes" sizes;
    case "used again" used_again_after_use;
    case "not all are kept" not_all_are_kept;
    case "after an exception" after_an_exception;
    case "what a send takes" what_a_send_takes;
  ]
