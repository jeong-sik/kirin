module Body = Kirin_http.Body
module Framing = Kirin_http.Framing

let error = Alcotest.testable Body.pp_error ( = )
let contents = Alcotest.(result string error)

let no_limit = max_int

let body ?(limit = no_limit) framing r =
  Body.of_connection r framing ~ensure:(Kirin_http.Input.ensure r) ~limit

(* The body of [framing] in [wire], and the connection it came from. *)
let of_wire ?limit ?max_size ?(cuts = []) framing wire =
  let r = Wire.reader ?max_size (Wire.split cuts wire) in
  body ?limit framing r, r

let chunked = Framing.Chunked

let read ?limit ?max_size ?cuts framing wire =
  Body.to_result (fst (of_wire ?limit ?max_size ?cuts framing wire))

let next = "GET / HTTP/1.1\r\n"

let leaves_the_next_request framing wire expected () =
  Eio_mock.Backend.run @@ fun () ->
  for cut = 0 to String.length wire do
    let b, r = of_wire ~cuts:[ cut ] framing (wire ^ next) in
    Alcotest.(check string) "body" expected (Body.to_string b);
    Alcotest.(check string) "again" expected (Body.to_string b);
    Alcotest.(check string) "the next request" next (Wire.rest r)
  done

let hello_chunks = "3\r\nhel\r\n02;a=b\r\nlo\r\n0\r\nX-T: 1\r\nY:\r\n\r\n"

let cut_short () =
  Eio_mock.Backend.run @@ fun () ->
  Alcotest.check contents "sized" (Error Body.Cut_short) (read (Length 5) "hell");
  for length = 0 to String.length hello_chunks - 1 do
    Alcotest.check contents (Printf.sprintf "%d bytes" length) (Error Body.Cut_short)
      (read chunked (String.sub hello_chunks 0 length))
  done

let malformed_chunks () =
  Eio_mock.Backend.run @@ fun () ->
  List.iter
    (fun wire ->
      Alcotest.check contents (Printf.sprintf "%S" wire) (Error Body.Bad_chunk) (read chunked wire))
    [
      "\r\n"; "g\r\n"; "-1\r\n"; "+1\r\na\r\n"; " 1\r\na\r\n"; "0x1\r\na\r\n"; "1 \r\na\r\n"; "1\na\r\n";
      "1 a\r\na\r\n"; "1\r\nab\r\n"; "1\r\na\n0\r\n\r\n"; "1\r\na\r\r\n"; ";a\r\n";
      "1;a\nb\r\na\r\n"; "1;a\rb\r\na\r\n"; "1;\x00\r\na\r\n";
      "0\r\nGET / HTTP/1.1\r\n\r\n"; "0\r\na : b\r\n\r\n"; "0\r\na: b\n\r\n"; "0\r\n\n";
      "1_0\r\n"; "1\r\na\r\n\r\n";
    ]

let extras () =
  Eio_mock.Backend.run @@ fun () ->
  let max_size = 2 * Body.max_chunk_extras in
  let extension n = "0;" ^ String.make (n - 1) 'a' ^ "\r\n\r\n" in
  let trailer n = "0\r\na:" ^ String.make (n - 2) 'b' ^ "\r\n\r\n" in
  let check name expected wire = Alcotest.check contents name expected (read ~max_size chunked wire) in
  check "extension that fits" (Ok "") (extension Body.max_chunk_extras);
  check "extension too long" (Error Body.Bad_chunk) (extension (Body.max_chunk_extras + 1));
  check "trailer that fits" (Ok "") (trailer Body.max_chunk_extras);
  check "trailer too long" (Error Body.Bad_chunk) (trailer (Body.max_chunk_extras + 1));
  let small = "1;" ^ String.make 100 'a' ^ "\r\nx\r\n" in
  let many = String.concat "" (List.init 1000 (fun _ -> small)) in
  check "many extensions" (Error Body.Bad_chunk) (many ^ "0\r\n\r\n");
  (* A stream that goes on for a long time may have one in each of its chunks. *)
  let chunk = Printf.sprintf "64;%s\r\n%s\r\n" (String.make 90 'a') (String.make 100 'x') in
  let long = String.concat "" (List.init 1000 (fun _ -> chunk)) in
  check "no more extensions than data" (Ok (String.make 100_000 'x')) (long ^ "0\r\n\r\n");
  (* Chunks of one byte alone are fine, however many there are. *)
  let ones = String.concat "" (List.init 20_000 (fun _ -> "1\r\nx\r\n")) in
  check "chunks of one byte" (Ok (String.make 20_000 'x')) (ones ^ "0\r\n\r\n");
  check "a line longer than the buffer" (Error Body.Bad_chunk) ("0;" ^ String.make (3 * max_size) 'a')

(* The limit is checked against what the client announces: nothing of a body
   that is too long is waited for. *)
let limits () =
  Eio_mock.Backend.run @@ fun () ->
  let too_large = Error (Body.Too_large { limit = 5 }) in
  Alcotest.check contents "sized, as long as allowed" (Ok "hello") (read ~limit:5 (Length 5) "hello");
  Alcotest.check contents "sized, too long" too_large (read ~limit:5 (Length 6) "");
  Alcotest.check contents "chunked, as long as allowed" (Ok "hello") (read ~limit:5 chunked hello_chunks);
  Alcotest.check contents "chunked, too long" too_large (read ~limit:5 chunked "3\r\nabc\r\n3\r\n");
  Alcotest.check contents "a chunk no integer can hold"
    (Error (Body.Too_large { limit = max_int }))
    (read chunked "ffffffffffffffffff\r\n");
  let b, _ = of_wire ~limit:1 (Length 5) "hello" in
  Body.set_limit b 5;
  Alcotest.check contents "raised before the first read" (Ok "hello") (Body.to_result b)

(* A body that goes on until [wire] ends. *)
let until_end ?(limit = no_limit) ?(cuts = []) ?(at_end = End_of_file) wire =
  let r = Wire.reader (Wire.split cuts wire) in
  let ensure n = try Kirin_http.Input.ensure r n with End_of_file -> raise at_end in
  Body.until_end r ~ensure ~limit

let ends_with_the_connection () =
  Eio_mock.Backend.run @@ fun () ->
  let check name expected body = Alcotest.check contents name expected (Body.to_result body) in
  for cut = 0 to 5 do
    check "whole" (Ok "hello") (until_end ~cuts:[ cut ] "hello")
  done;
  check "empty" (Ok "") (until_end "");
  check "as long as allowed" (Ok "hello") (until_end ~limit:5 ~cuts:[ 3 ] "hello");
  check "too long" (Error (Body.Too_large { limit = 4 })) (until_end ~limit:4 ~cuts:[ 3 ] "hello");
  check "cut" (Error Body.Cut_short) (until_end ~at_end:(Body.Failed Cut_short) "hello");
  let body = until_end "hello" in
  Alcotest.(check (option int)) "nobody knows the length" None (Body.length body);
  Alcotest.(check (option int)) "nobody knows what is left" None (Body.left body);
  ignore (Body.to_string body);
  Alcotest.(check (option int)) "nothing is left" (Some 0) (Body.left body);
  Alcotest.(check bool) "the end is near" true (Body.discard (until_end "hello") ~at_most:5);
  Alcotest.(check bool) "the end is too far" false (Body.discard (until_end "hello") ~at_most:4)

let read_some source n =
  let dst = Cstruct.create n in
  let n = Eio.Flow.single_read source dst in
  Cstruct.to_string ~len:n dst

let source_all b = Eio.Flow.read_all (Body.source b)

(* The body as a reader sees it that asks for [step] bytes at a time. *)
let source_in_steps b step =
  let source = Body.source b in
  let out = Buffer.create 100 in
  let rec go () =
    match read_some source step with
    | s -> Buffer.add_string out s; go ()
    | exception End_of_file -> Buffer.contents out
  in
  go ()

let sources () =
  Eio_mock.Backend.run @@ fun () ->
  let fresh () = fst (of_wire chunked hello_chunks) in
  Alcotest.(check string) "streamed" "hello" (source_all (fresh ()));
  let b = fresh () in
  ignore (Body.to_string b);
  Alcotest.(check string) "after to_string" "hello" (source_all b);
  Alcotest.(check string) "and once more" "hello" (source_all b);
  Alcotest.(check string) "and byte by byte" "hello" (source_in_steps b 1);
  Alcotest.(check string) "until the end, byte by byte" "hello" (source_in_steps (until_end "hello") 1);
  let b = fresh () in
  let early = Body.source b in
  ignore (Body.to_string b);
  Alcotest.(check string) "a source made before to_string" "hello" (Eio.Flow.read_all early);
  let b = fresh () in
  let one = Body.source b and two = Body.source b in
  Alcotest.(check string) "one byte" "h" (read_some one 1);
  let gone name f =
    match f () with
    | exception Invalid_argument _ -> ()
    | (_ : string) -> Alcotest.failf "%s: read bytes that are gone" name
  in
  gone "another source" (fun () -> read_some two 1);
  gone "to_string" (fun () -> Body.to_string b);
  Alcotest.(check string) "the first one goes on" "ello" (Eio.Flow.read_all one);
  gone "after the end" (fun () -> Body.to_string b)

let of_string () =
  let b = Body.of_string "hello" in
  Alcotest.(check string) "whole" "hello" (Body.to_string b);
  Alcotest.(check string) "streamed" "hello" (source_all b);
  Alcotest.(check (option int)) "length" (Some 5) (Body.length b);
  Alcotest.(check bool) "nothing to discard" true (Body.discard b ~at_most:0)

let same_error_again () =
  Eio_mock.Backend.run @@ fun () ->
  let b, _ = of_wire chunked "3\r\nabc\r\nx\r\n" in
  let source = Body.source b in
  Alcotest.(check string) "what came before" "abc" (read_some source 10);
  Alcotest.check_raises "source" (Body.Failed Bad_chunk) (fun () -> ignore (read_some source 10));
  Alcotest.check_raises "source again" (Body.Failed Bad_chunk) (fun () -> ignore (read_some source 10));
  Alcotest.check contents "to_string" (Error Body.Bad_chunk) (Body.to_result b);
  Alcotest.(check bool) "the connection is lost" false (Body.discard b ~at_most:max_int)

let scripted () =
  let connection = Wire.scripted () in
  let r =
    Kirin_http.Input.create ~initial_size:64 ~max_size:Wire.max_size (Wire.source connection)
  in
  r, Wire.arrives connection

(* A handler that gave up waiting, on a timeout for example, has lost nothing
   when it asks again. *)
let interrupted () =
  Eio_mock.Backend.run @@ fun () ->
  let r, arrives = scripted () in
  let b = body (Length 10) r in
  arrives "hello";
  Wire.interrupt (fun () -> ignore (Body.to_string b));
  arrives "world";
  Alcotest.(check string) "the whole body" "helloworld" (Body.to_string b)

let read_by_two_fibers () =
  Eio_mock.Backend.run @@ fun () ->
  let r, arrives = scripted () in
  let b = body (Length 10) r in
  let read () = Alcotest.(check string) "the whole body" "helloworld" (Body.to_string b) in
  Eio.Fiber.all
    [ read; read; (fun () -> arrives "hello"; Eio.Fiber.yield (); arrives "world"); read ]

(* A body of one megabyte that was only announced takes no megabyte. *)
let memory_follows_the_data () =
  Eio_mock.Backend.run @@ fun () ->
  let r, arrives = scripted () in
  let megabyte = 1024 * 1024 in
  let b = body (Length megabyte) r in
  arrives "hello";
  let before = Gc.allocated_bytes () in
  Wire.interrupt (fun () -> ignore (Body.to_string b));
  let allocated = int_of_float (Gc.allocated_bytes () -. before) in
  if allocated > megabyte / 10 then Alcotest.failf "%d bytes for a body of 5" allocated

let discards () =
  Eio_mock.Backend.run @@ fun () ->
  let check name expected framing wire ~at_most ~rest =
    let b, r = of_wire framing (wire ^ next) in
    Alcotest.(check bool) name expected (Body.discard b ~at_most);
    if expected then Alcotest.(check string) name rest (Wire.rest r)
  in
  check "no body" true (Length 0) "" ~at_most:0 ~rest:next;
  check "sized" true (Length 5) "hello" ~at_most:5 ~rest:next;
  check "sized, too much" false (Length 5) "hello" ~at_most:4 ~rest:"";
  check "chunked" true chunked hello_chunks ~at_most:5 ~rest:next;
  check "chunked, too much" false chunked hello_chunks ~at_most:4 ~rest:"";
  check "malformed" false chunked "x" ~at_most:max_int ~rest:"";
  (* None of it has arrived. Waiting for it would not end. *)
  let r, _ = scripted () in
  let b = body (Length 5) r in
  Alcotest.(check bool) "too much is known at once" false (Body.discard b ~at_most:4);
  let b, _ = of_wire (Length 5) "hello" in
  Alcotest.(check (option int)) "all is left" (Some 5) (Body.left b);
  ignore (read_some (Body.source b) 2);
  Alcotest.(check (option int)) "three are left" (Some 3) (Body.left b);
  let b, _ = of_wire chunked hello_chunks in
  Alcotest.(check (option int)) "nobody knows" None (Body.left b)

let error_statuses () =
  List.iter
    (fun (e, expected) ->
      Alcotest.(check int) (Fmt.str "%a" Body.pp_error e) expected
        (Http.Status.to_int (Body.error_status e)))
    [ (Body.Too_large { limit = 1 }, 413); (Cut_short, 400); (Bad_chunk, 400); (Timed_out, 408) ]

let gen_chunks =
  QCheck2.Gen.(
    let data = string_size ~gen:char (int_range 1 200) in
    let zeros = map (fun n -> String.make n '0') (int_range 0 3) in
    let extension = Wire.one_of [ ""; ""; ""; ";a"; ";a=b"; " ; a=\"b c\"" ] in
    let chunk =
      map3
        (fun data zeros extension ->
          data, Printf.sprintf "%s%x%s\r\n%s\r\n" zeros (String.length data) extension data)
        data zeros extension
    in
    let* chunks = list_size (int_range 0 20) chunk in
    let* trailers = list_size (int_range 0 2) (Wire.one_of [ "A: b\r\n"; "x-y:\r\n" ]) in
    let expected = String.concat "" (List.map fst chunks) in
    pure (expected, String.concat "" (List.map snd chunks) ^ "0\r\n" ^ String.concat "" trailers ^ "\r\n"))

let gen_cuts = QCheck2.Gen.(list_size (int_range 0 10) (int_range 0 2000))

let any_chunks =
  QCheck2.Test.make ~name:"any chunks, in any pieces, by any reads" ~count:500
    QCheck2.Gen.(triple gen_chunks gen_cuts (int_range 1 300))
    (fun ((expected, wire), cuts, step) ->
      Eio_mock.Backend.run @@ fun () ->
      let whole, r = of_wire ~cuts chunked (wire ^ next) in
      let same = Body.to_string whole = expected && Wire.rest r = next in
      let streamed, r = of_wire ~cuts chunked (wire ^ next) in
      same
      && source_in_steps whole step = expected
      && source_in_steps streamed step = expected
      && Wire.rest r = next)

(* A damaged body fails or ends somewhere, and never yields more than it
   carries. *)
let damaged_chunks =
  QCheck2.Test.make ~name:"damaged chunks" ~count:1_000
    QCheck2.Gen.(triple gen_chunks (int_range 0 5000) char)
    (fun ((_, wire), at, c) ->
      Eio_mock.Backend.run @@ fun () ->
      let damaged = Bytes.of_string wire in
      Bytes.set damaged (at mod Bytes.length damaged) c;
      match read chunked (Bytes.to_string damaged) with
      | Ok s -> String.length s <= String.length wire
      | Error _ -> true)

let another_domain () =
  Eio_mock.Backend.run @@ fun () ->
  let b, _ = of_wire (Length 5) "hello" in
  let read_elsewhere () =
    Domain.join
      (Domain.spawn (fun () ->
         match Body.to_string b with
         | text -> text
         | exception Invalid_argument _ -> "refused"))
  in
  Alcotest.(check string) "that of the connection reads" "refused" (read_elsewhere ());
  Alcotest.(check string) "nothing is lost" "hello" (Body.to_string b);
  Alcotest.(check string) "what was read can go anywhere" "hello" (read_elsewhere ())

let tests =
  [
    Alcotest.test_case "sized" `Quick (leaves_the_next_request (Length 5) "hello" "hello");
    Alcotest.test_case "no body" `Quick (leaves_the_next_request (Length 0) "" "");
    Alcotest.test_case "chunked" `Quick (leaves_the_next_request chunked hello_chunks "hello");
    Alcotest.test_case "cut short" `Quick cut_short;
    Alcotest.test_case "malformed chunks" `Quick malformed_chunks;
    Alcotest.test_case "extensions and trailers are limited" `Quick extras;
    Alcotest.test_case "limits" `Quick limits;
    Alcotest.test_case "until the connection ends" `Quick ends_with_the_connection;
    Alcotest.test_case "sources" `Quick sources;
    Alcotest.test_case "a body from a string" `Quick of_string;
    Alcotest.test_case "the same error again" `Quick same_error_again;
    Alcotest.test_case "an interrupted read" `Quick interrupted;
    Alcotest.test_case "read by several fibers" `Quick read_by_two_fibers;
    Alcotest.test_case "read by another domain" `Quick another_domain;
    Alcotest.test_case "memory follows the data" `Quick memory_follows_the_data;
    Alcotest.test_case "discarding the rest" `Quick discards;
    Alcotest.test_case "statuses of the errors" `Quick error_statuses;
    QCheck_alcotest.to_alcotest any_chunks;
    QCheck_alcotest.to_alcotest damaged_chunks;
  ]
