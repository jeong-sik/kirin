(* A network that cuts what is written, and joins it. *)

module T = Kirin_testing
module C = T.Connection
module Client = Kirin_client

let home = "http://localhost"
let check_texts = Alcotest.(check (list string))
let written = [ "one "; "two "; "three" ]

(* What the reads get of it, when all of it has arrived. *)
let portions =
  let letters = List.map (String.make 1) (List.of_seq (String.to_seq "one two three")) in
  [
    "each write", Fun.id, written;
    "byte by byte", T.in_pieces 1, letters;
    "five bytes", T.in_pieces 5, [ "one t"; "wo th"; "ree" ];
    "all at once", T.in_pieces max_int, [ "one two three" ];
  ]

let reads flow =
  let buffer = Cstruct.create 100 in
  let rec go before =
    match Eio.Flow.single_read flow buffer with
    | n -> go (Cstruct.to_string ~len:n buffer :: before)
    | exception End_of_file -> List.rev before
  in
  go []

let for_the_server () =
  T.run @@ fun t ->
  let got = ref [] in
  T.serve_by_hand t home (fun flow ->
    Kirin.Time_compat.sleep 1.;
    got := reads flow);
  List.iter
    (fun (name, change, expected) ->
      let c = C.connect (change t) home in
      List.iter (C.send c) written;
      C.leave c;
      T.sleep t 2.;
      check_texts name expected !got)
    portions

let for_the_client () =
  T.run @@ fun t ->
  T.serve_by_hand t home (fun flow ->
    List.iter (fun text -> Eio.Flow.copy_string text flow) written);
  List.iter
    (fun (name, change, expected) ->
      let c = C.connect (change t) home in
      T.sleep t 1.;
      check_texts name expected (reads (C.flow c)))
    portions

(* A client that takes each read for a line. *)
let a_wrong_program () =
  T.run @@ fun t ->
  let lines = [ "{\"a\":1}\n"; "{\"b\":2}\n" ] in
  T.serve t home (fun _ -> Kirin.stream (fun send -> List.iter send lines));
  let read_by client =
    let body (response : _ Client.response) = reads (Client.Body.source response.body) in
    T.ok (Client.with_response client `GET home body)
  in
  check_texts "it looks right" lines (read_by (T.client t));
  let pieces = read_by (T.client (T.in_pieces 5 t)) in
  Alcotest.(check bool) "and is not" false (List.mem (List.hd lines) pieces);
  Alcotest.(check string) "nothing is lost" (String.concat "" lines) (String.concat "" pieces)

(* What does not depend on the network: a request, a WebSocket and TLS. *)
let whole_conversations () =
  T.run @@ fun t ->
  let echo req =
    match Kirin.Request.path req with
    | "/chat" -> Kirin.Websocket.(upgrade req (fun ws -> iter (send ws) ws))
    | _ -> Kirin.text (Kirin.body req)
  in
  let shop = "https://shop.example" in
  T.serve t shop echo;
  let bytes = String.init 5000 (fun i -> Char.chr (Char.code 'a' + (i mod 26))) in
  List.iter
    (fun size ->
      let t = T.in_pieces size t in
      let name what = Printf.sprintf "%s in pieces of %d" what size in
      let answer = T.ok (Client.post (T.client t) shop ~body:{ content_type = "a/b"; bytes }) in
      Alcotest.(check string) (name "a request") bytes answer.body;
      let ws = T.Websocket.connect t "wss://shop.example/chat" in
      T.Websocket.send ws (Text bytes);
      let came_back = T.Websocket.receive ws = Some (Kirin.Websocket.Text bytes) in
      Alcotest.(check bool) (name "a message") true came_back;
      T.Websocket.close ws)
    [ 1; 1000; max_int ]

(* What the first read of a server gets, when everything comes in pieces of three bytes. *)
let every_client () =
  T.run @@ fun t ->
  let first = ref 0 in
  let read flow = first := Eio.Flow.single_read flow (Cstruct.create 100) in
  T.serve_by_hand t "http://by.hand" read;
  T.serve_by_hand t "https://by.hand" read;
  let t = T.in_pieces 3 t in
  let ask url =
    match Client.get (T.client t) url with
    | Ok _ -> Alcotest.fail "there is no answer"
    | Error _ -> ()
  in
  ask "http://by.hand";
  Alcotest.(check int) "of a client" 3 !first;
  first := 0;
  (match T.Websocket.connect t "ws://by.hand" with
   | _ -> Alcotest.fail "there is no answer"
   | exception Failure _ -> ());
  Alcotest.(check int) "of a page" 3 !first;
  ask "https://by.hand";
  Alcotest.(check bool) "inside of TLS it is a record" true (!first > 3)

let with_an_address () =
  T.run @@ fun t ->
  let got = ref [] in
  T.serve t home (fun req ->
    Kirin.text (Option.fold (Kirin.Request.client req) ~none:"-" ~some:Kirin.Ip.to_string));
  T.serve_by_hand t "http://by.hand" (fun flow -> got := reads flow);
  let t = T.from "192.0.2.1" (T.in_pieces 2 t) in
  Alcotest.(check string) "the address" "192.0.2.1" (T.ok (Client.get (T.client t) home)).body;
  let c = C.connect t "http://by.hand" in
  C.send c "abc";
  C.leave c;
  T.sleep t 0.;
  check_texts "and the pieces" [ "ab"; "c" ] !got

let no_size () =
  T.run @@ fun t ->
  match T.in_pieces 0 t with
  | _ -> Alcotest.fail "nothing would ever arrive"
  | exception Invalid_argument _ -> ()

let tests =
  [
    "what a server reads", `Quick, for_the_server;
    "what a client reads", `Quick, for_the_client;
    "a program that is wrong", `Quick, a_wrong_program;
    "whole conversations", `Quick, whole_conversations;
    "every client", `Quick, every_client;
    "from another address", `Quick, with_an_address;
    "pieces of nothing", `Quick, no_size;
  ]
