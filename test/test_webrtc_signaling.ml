(* Pages that want to find each other for WebRTC, on a clock that needs no
   waiting. *)

module C = Test_client
module Signaling = Kirin.WebRTC.Signaling

open Test_frames

let serve handler request = Kirin.Response.to_http (handler (Kirin.Request.of_connection request))

(* "/a?name=ann" is the way into the room "a", and the others learn the name. *)
let app ?ice_servers ?(about = fun name -> `Assoc [ ("name", `String name) ]) relay =
  let join req =
    Signaling.join relay req ~room:(Kirin.param "room" req) ?ice_servers
      ?about:(Option.map about (Kirin.query "name" req))
  in
  Kirin.router [ Kirin.get "/:room" join ]

let handshake ?name room =
  let query = Option.fold name ~none:"" ~some:(fun name -> "?name=" ^ name) in
  ask ~target:("/" ^ room ^ query) fields

let signal_to receiver data = frame Text (Printf.sprintf {|{"to":%S,"data":%s}|} receiver data)

let id_in text = Yojson.Safe.Util.(to_string (member "id" (Yojson.Safe.from_string text)))

(* Time in which nothing is left to do. *)
let an_instant = 0.001

type page = { wire : C.t; mutable read : int  (* so many frames were looked at *) }

(* Ids are random. Where a page gets the id of somebody, a test reads the name. *)
type site = {
  relay : Signaling.t;
  come : ?room:string -> string -> page;
  got : page -> string list;  (* since the last look *)
  tell : page -> string -> string -> unit;  (* the name of the other one, and the data *)
}

let with_site ?max_peers ?ice_servers ?about fn =
  let relay = Signaling.create ?max_peers () in
  let respond = serve (app ?ice_servers ?about relay) in
  C.with_clients (fun ~sw:_ ~sleep:_ -> respond) @@ fun connect ->
  let ids = ref [] in
  let come ?(room = "a") name =
    let wire = connect () in
    C.send wire (handshake room ~name);
    wire.sleep an_instant;
    (match seen wire with
     | Frame (Text, welcome) :: _ -> ids := (name, id_in welcome) :: !ids
     | _ -> ());
    { wire; read = 0 }
  in
  let show = function
    | Frame (Text, text) ->
      List.fold_left
        (fun text (name, id) -> Str.global_replace (Str.regexp_string id) name text)
        text !ids
    | Frame (Close, payload) when String.length payload >= 2 ->
      Printf.sprintf "%d %s" (String.get_uint16_be payload 0)
        (String.sub payload 2 (String.length payload - 2))
    | other -> Fmt.str "%a" pp_seen other
  in
  let got page =
    page.wire.sleep an_instant;
    let all = seen page.wire in
    let news = List.filteri (fun i _ -> i >= page.read) all in
    page.read <- List.length all;
    List.map show news
  in
  let tell page name data = C.send page.wire (signal_to (List.assoc name !ids) data) in
  fn { relay; come; got; tell }

let person name = Printf.sprintf {|"id":"%s","about":{"name":"%s"}|} name name

let welcome ?(ice_servers = "[]") name others =
  Printf.sprintf {|{"type":"welcome","id":"%s","peers":[%s],"iceServers":%s}|} name
    (String.concat "," (List.map (fun other -> "{" ^ person other ^ "}") others))
    ice_servers

let joined name = Printf.sprintf {|{"type":"joined",%s}|} (person name)
let left name = Printf.sprintf {|{"type":"left","id":"%s"}|} name
let signal name data = Printf.sprintf {|{"type":"signal","from":"%s","data":%s}|} name data

(* The beginning of a long message says enough. *)
let check name expected got =
  let short text = if String.length text <= 200 then text else String.sub text 0 200 in
  Alcotest.(check (list string)) name (List.map short expected) (List.map short got)

let check_rooms name expected relay =
  Alcotest.(check (list (pair string int))) name expected (Signaling.rooms relay)

(* -- What pages get --------------------------------------------------------- *)

let a_call () =
  with_site @@ fun { relay; come; got; tell } ->
  let ann = come "ann" in
  check "the first one" [ welcome "ann" [] ] (got ann);
  let bob = come "bob" in
  check "the second one" [ welcome "bob" [ "ann" ] ] (got bob);
  check "the first one learns of it" [ joined "bob" ] (got ann);
  let offer = {|{"description":{"type":"offer","sdp":"v=0\r\n"}}|}
  and candidate = {|{"candidate":{"candidate":"candidate:1 1 udp 1 ::1 9 typ host","sdpMid":"0"}}|}
  and answer = {|{"description":{"type":"answer","sdp":"v=0\r\n"}}|} in
  tell bob "ann" offer;
  tell bob "ann" candidate;
  check "the offer" [ signal "bob" offer; signal "bob" candidate ] (got ann);
  tell ann "bob" answer;
  check "the answer" [ signal "ann" answer ] (got bob);
  check "nobody hears himself" [] (got ann);
  check_rooms "both are there" [ ("a", 2) ] relay

let only_for_one () =
  with_site @@ fun { come; got; tell; _ } ->
  let ann = come "ann" in
  let bob = come "bob" in
  let eve = come "eve" in
  let far = come ~room:"b" "far" in
  List.iter (fun page -> ignore (got page : string list)) [ ann; bob; eve ];
  check "another room is empty" [ welcome "far" [] ] (got far);
  tell ann "bob" "1";
  tell ann "far" "2";
  check "the one it is for" [ signal "ann" "1" ] (got bob);
  check "somebody else in the room" [] (got eve);
  check "somebody in another room" [] (got far);
  tell ann "bob" "3";
  check "the sender may go on" [ signal "ann" "3" ] (got bob)

(* The relay does not look into the data, so it must not change them either. *)
let any_data () =
  with_site @@ fun { come; got; tell; _ } ->
  let ann = come "ann" in
  let bob = come "bob" in
  ignore (got bob : string list);
  List.iter
    (fun data ->
      tell ann "bob" data;
      check data [ signal "ann" data ] (got bob))
    [ {|{"a":[1,2.5,null,true,"é안녕\u0000\"\\"],"b":12345678901234567890,"a":{}}|}; "null";
      {|""|}; Printf.sprintf "%S" (String.make 60_000 'x') ]

let ice_servers () =
  let ice_servers =
    [ { Kirin.WebRTC.urls = [ "stun:example.com" ]; username = None; credential = None };
      { Kirin.WebRTC.urls = [ "turn:a.org"; "turns:a.org" ]; username = Some "ann";
        credential = Some "s3cret" } ]
  in
  with_site ~ice_servers @@ fun { come; got; _ } ->
  let expected =
    {|[{"urls":["stun:example.com"]},|}
    ^ {|{"urls":["turn:a.org","turns:a.org"],"username":"ann","credential":"s3cret"}]|}
  in
  check "as RTCPeerConnection takes them"
    [ welcome "ann" [] ~ice_servers:expected ]
    (got (come "ann"))

(* The numbers of the standard library would be the same again. *)
let ids_that_nobody_can_guess () =
  with_site @@ fun { come; _ } ->
  let id_of_the_next name =
    Random.init 7;
    match seen (come name).wire with
    | Frame (Text, welcome) :: _ -> id_in welcome
    | _ -> Alcotest.fail "no welcome"
  in
  let one = id_of_the_next "one" in
  let is_hex = function '0' .. '9' | 'a' .. 'f' -> true | _ -> false in
  Alcotest.(check bool) "24 digits" true (String.length one = 24 && String.for_all is_hex one);
  Alcotest.(check bool) "another one each time" false (String.equal one (id_of_the_next "two"))

(* -- The end ---------------------------------------------------------------- *)

let ways_to_leave () =
  let check_way name leave =
    with_site @@ fun { relay; come; got; _ } ->
    let ann = come "ann" in
    let bob = come "bob" in
    ignore (got ann : string list);
    leave bob.wire;
    check (name ^ ": the other one learns of it") [ left "bob" ] (got ann);
    check_rooms name [ ("a", 1) ] relay;
    leave ann.wire;
    ann.wire.sleep an_instant;
    check_rooms (name ^ ": the room ends with the last one") [] relay
  in
  check_way "a page is closed" (fun wire -> C.send wire (frame Close (code 1001)));
  check_way "a connection ends" C.leave;
  check_way "a connection breaks" C.break;
  with_site @@ fun { relay; come; _ } ->
  let ann = come "ann" in
  ann.wire.sleep 100.;
  check_rooms "nobody answers the pings" [] relay

let the_server_stops () =
  with_site @@ fun { relay; come; got; _ } ->
  let ann = come "ann" in
  ignore (got ann : string list);
  ann.wire.finish ();
  check "the page can go to another one" [ "1001 " ] (got ann);
  check_rooms "nobody is there" [] relay

let filler = String.make 60_000 'x'

(* So many messages with it are more than 1 MiB. *)
let too_many = 18

let one_that_does_not_read () =
  with_site @@ fun { relay; come; got; tell } ->
  let ann = come "ann" in
  let bob = come "bob" in
  let eve = come "eve" in
  let dan = come "dan" in
  List.iter (fun page -> ignore (got page : string list)) [ ann; bob; eve; dan ];
  let long number = Printf.sprintf "[%d,%S]" number filler in
  let send_long first last =
    for number = first to last do
      tell ann "bob" (long number)
    done
  in
  C.take_only bob.wire 0;
  send_long 1 (too_many - 1);
  tell ann "eve" "1";
  check "less than 1 MiB waits" [ signal "ann" "1" ] (got eve);
  send_long too_many 40;
  tell ann "eve" "2";
  tell dan "bob" "3";
  tell dan "eve" "4";
  check "only the one who has sent so much has to wait" [ signal "dan" "4" ] (got eve);
  check_rooms "nobody has to go" [ ("a", 4) ] relay;
  C.take_only bob.wire max_int;
  let from_dan, from_ann = List.partition (String.equal (signal "dan" "3")) (got bob) in
  check "it reads again, and gets everything"
    (List.init 40 (fun i -> signal "ann" (long (i + 1))))
    from_ann;
  check "from everybody" [ signal "dan" "3" ] from_dan;
  check "the one who had to wait goes on" [ signal "ann" "2" ] (got eve);
  C.take_only bob.wire 0;
  send_long 1 40;
  tell ann "eve" "5";
  check "it does not read again" [] (got eve);
  C.break bob.wire;
  check "nobody waits for one that is gone" [ left "bob"; signal "ann" "5" ] (got eve)

let news_that_nobody_reads () =
  let about name = `String (name ^ filler) in
  let joined name =
    Printf.sprintf {|{"type":"joined","id":"%s","about":"%s%s"}|} name name filler
  in
  with_site ~about @@ fun { relay; come; got; _ } ->
  let ann = come "ann" in
  let bob = come "bob" in
  List.iter (fun page -> ignore (got page : string list)) [ ann; bob ];
  C.take_only bob.wire 0;
  let name i = Printf.sprintf "guest-%d" i in
  let guests = List.init (too_many - 1) (fun i -> come (name i)) in
  check_rooms "less than 1 MiB waits" [ ("a", 2 + List.length guests) ] relay;
  check "the others get their news" (List.init (too_many - 1) (fun i -> joined (name i))) (got ann);
  let last = come "last" in
  C.take_only bob.wire max_int;
  check "it has to go" [ joined (name 0); "1008 you do not read what comes" ] (got bob);
  check "the others learn of it" [ joined "last"; left "bob" ] (got ann);
  check "also the last one" [ left "bob" ] (List.tl (got last))

let wrong_messages () =
  let check_wrong name message is_expected =
    with_site @@ fun { relay; come; got; _ } ->
    let ann = come "ann" in
    let bob = come "bob" in
    List.iter (fun page -> ignore (got page : string list)) [ ann; bob ];
    C.send bob.wire message;
    (match got bob with
     | [ close ] when is_expected close -> ()
     | other -> Alcotest.failf "%s: %a" name Fmt.(Dump.list string) other);
    check (name ^ ": the other one") [ left "bob" ] (got ann);
    check_rooms name [ ("a", 1) ] relay
  in
  let check_text name text why = check_wrong name (frame Text text) (String.equal ("1008 " ^ why)) in
  check_text "no JSON" "hello" "the message must be JSON: byte 0: unexpected 'h'";
  check_text "no object" "[]" "the input must be an object";
  check_text "for nobody" {|{"data":1}|} "to is required";
  check_text "without data" {|{"to":"a"}|} "data is required";
  check_text "nothing in it" "{}" "to is required (and more)";
  check_text "a number as the id" {|{"to":1,"data":1}|} "to must be a string";
  check_wrong "bytes" (frame Binary {|{"to":"a","data":1}|})
    (String.equal "1003 messages are JSON texts");
  check_wrong "too long"
    (frame Text (String.make 65_537 ' '))
    (String.starts_with ~prefix:"1009 ")

(* -- Who may come ----------------------------------------------------------- *)

let a_full_room () =
  with_site ~max_peers:2 @@ fun { relay; come; got; _ } ->
  let ann = come "ann" in
  let bob = come "bob" in
  check "no place" [ "1013 the room is full" ] (got (come "eve"));
  check "nobody hears of it" [ welcome "ann" []; joined "bob" ] (got ann);
  check_rooms "still two" [ ("a", 2) ] relay;
  check "another room has places" [ welcome "eve" [] ] (got (come ~room:"b" "eve"));
  C.leave bob.wire;
  check "there is a place again" [ left "bob" ] (got ann);
  check "for the next one" [ welcome "dan" [ "ann" ] ] (got (come "dan"));
  match Signaling.create ~max_peers:0 () with
  | exception Invalid_argument _ -> ()
  | _ -> Alcotest.fail "a room without a place"

(* Whoever only asks does not leave a room behind. *)
let without_a_connection () =
  let relay = Signaling.create () in
  let status headers =
    let headers = ("Host", "example.com") :: headers in
    Kirin.Response.status_code (app relay (Kirin.Request.make `GET "/a" ~headers))
  in
  Alcotest.(check int) "an ordinary request" 426 (status []);
  Alcotest.(check int) "a page of another site" 403
    (status (("Origin", "https://example.org") :: fields));
  Alcotest.(check int) "a page of this site" 101
    (status (("Origin", "https://example.com") :: fields));
  check_rooms "nobody is there" [] relay

(* It would go to everybody in the room, and to everybody who comes later. Their connections
   would end with it, and not the one that it came with. *)
let what_nobody_could_read () =
  with_site @@ fun { relay; come; got; _ } ->
  let ann = come "ann" in
  let handshake = Kirin.Request.make `GET "/a" ~headers:(("Host", "example.com") :: fields) in
  List.iter
    (fun (name, about) ->
      match Signaling.join relay handshake ~room:"a" ~about with
      | exception Invalid_argument _ -> ()
      | (_ : Kirin.Response.t) -> Alcotest.failf "%s: accepted" name)
    [ ("a name cut inside of a character", `Assoc [ ("name", `String "\xec\x95") ]);
      ("a member", `Assoc [ ("caf\xe9", `Null) ]);
      ("no number", `List [ `Float nan ]) ];
  check "the next one can come" [ welcome "bob" [ "ann" ] ] (got (come "bob"));
  check "nobody has noticed" [ welcome "ann" []; joined "bob" ] (got ann)

(* -- In any order ----------------------------------------------------------- *)

type step =
  | Come of string  (* into this room *)
  | Leave of int * [ `Close | `End | `Reset ]
  | Signal of int * int  (* from, to *)
  | Wait

let show_step = function
  | Come room -> "come " ^ room
  | Leave (n, `Close) -> Printf.sprintf "%d closes" n
  | Leave (n, `End) -> Printf.sprintf "%d ends" n
  | Leave (n, `Reset) -> Printf.sprintf "%d breaks" n
  | Signal (from, receiver) -> Printf.sprintf "%d to %d" from receiver
  | Wait -> "wait"

let step =
  QCheck2.Gen.(
    let anybody = int_bound 20 in
    let come = map (fun is_a -> Come (if is_a then "a" else "b")) bool
    and signal = map2 (fun from receiver -> Signal (from, receiver)) anybody anybody
    and leave =
      map2 (fun n how -> Leave (n, how)) anybody
        (oneof [ pure `Close; pure `End; pure `Reset ])
    in
    oneof [ come; come; leave; signal; signal; signal; signal; pure Wait ])

type visitor = {
  number : int;
  room : string;
  its : C.t;
  mutable is_here : bool;
  mutable sent : (int * int) list;  (* whom it has told what, the last one first *)
}

(* None for one that was gone before the server had answered. *)
let texts visitor =
  if C.received visitor.its = "" then []
  else List.filter_map (function Frame (Text, text) -> Some text | _ -> None) (seen visitor.its)

(* What a page can make of its messages: who is there, and what it was told. *)
let follow visitor =
  let open Yojson.Safe.Util in
  let wrong what text = QCheck2.Test.fail_reportf "%d gets %s: %s" visitor.number what text in
  let rec go there told = function
    | [] -> (there, List.rev told)
    | text :: rest -> (
        let json = Yojson.Safe.from_string text in
        let named field = to_string (member field json) in
        match named "type" with
        | "joined" when List.mem (named "id") there -> wrong "somebody again" text
        | "joined" -> go (named "id" :: there) told rest
        | "left" when List.mem (named "id") there ->
          go (List.filter (fun id -> id <> named "id") there) told rest
        | "signal" when List.mem (named "from") there ->
          go there ((named "from", to_int (member "data" json)) :: told) rest
        | "welcome" -> wrong "a second welcome" text
        | _ -> wrong "something about a stranger" text)
  in
  match texts visitor with
  | [] -> None
  | first :: rest ->
    let json = Yojson.Safe.from_string first in
    if to_string (member "type" json) <> "welcome" then wrong "no welcome" first;
    let there =
      List.map (fun peer -> to_string (member "id" peer)) (to_list (member "peers" json))
    in
    let there, told = go there [] rest in
    Some (to_string (member "id" json), there, told)

let rec is_prefix a b =
  match a, b with
  | [], _ -> true
  | x :: a, y :: b -> x = y && is_prefix a b
  | _ :: _, [] -> false

let play steps =
  let relay = Signaling.create () in
  let respond = serve (app relay) in
  C.with_clients (fun ~sw:_ ~sleep:_ -> respond) @@ fun connect ->
  let clock = connect () in
  let visitors = ref [] in
  let nth n =
    match !visitors with [] -> None | some -> Some (List.nth some (n mod List.length some))
  in
  let id_of visitor = match texts visitor with first :: _ -> Some (id_in first) | [] -> None in
  let take number = function
    | Wait -> clock.sleep an_instant
    | Come room ->
      let its = connect () in
      C.send its (handshake room);
      visitors := { number; room; its; is_here = true; sent = [] } :: !visitors
    | Leave (n, how) ->
      Option.iter
        (fun visitor ->
          if visitor.is_here then begin
            visitor.is_here <- false;
            match how with
            | `Close -> C.send visitor.its (frame Close (code 1000))
            | `End -> C.leave visitor.its
            | `Reset -> C.break visitor.its
          end)
        (nth n)
    | Signal (from, receiver) -> (
        match nth from, nth receiver with
        | Some sender, Some receiver when sender.is_here && sender != receiver -> (
            match id_of receiver with
            | None -> ()  (* it was gone at once, so nobody knows it *)
            | Some id ->
              C.send sender.its (signal_to id (string_of_int number));
              if sender.room = receiver.room && receiver.is_here then
                sender.sent <- (receiver.number, number) :: sender.sent)
        | _ -> ())
  in
  List.iteri
    (fun number step ->
      (* What a page knows of others, it has from the server. *)
      (match step with Signal _ -> clock.sleep an_instant | Come _ | Leave _ | Wait -> ());
      take number step)
    steps;
  clock.sleep an_instant;
  let known = List.filter_map (fun v -> Option.map (fun page -> (v, page)) (follow v)) !visitors in
  let here = List.filter (fun (v, _) -> v.is_here) known in
  let everybody_came_in =
    List.length here = List.length (List.filter (fun v -> v.is_here) !visitors)
  in
  let id (_, (id, _, _)) = id in
  let is_right (receiver, (own, there, told)) =
    let others =
      List.filter (fun (v, _) -> v.room = receiver.room && v.number <> receiver.number) here
    in
    let heard_from (sender, (sender_id, _, _)) =
      let data_of who = List.filter_map (fun (x, data) -> if x = who then Some data else None) in
      let was_told = data_of sender_id told
      and was_sent = data_of receiver.number (List.rev sender.sent) in
      if sender.is_here && receiver.is_here then was_told = was_sent else is_prefix was_told was_sent
    in
    ((not receiver.is_here)
     || List.sort String.compare there = List.sort String.compare (List.map id others))
    && (not (List.mem own there))
    && List.for_all heard_from known
  in
  let count room = List.length (List.filter (fun (v, _) -> v.room = room) here) in
  let rooms = List.filter (fun (_, count) -> count > 0) [ ("a", count "a"); ("b", count "b") ] in
  everybody_came_in && List.for_all is_right known && Signaling.rooms relay = rooms

let everybody_knows_who_is_there =
  QCheck2.Test.make ~name:"everybody knows who is there" ~count:200
    ~print:QCheck2.Print.(list show_step)
    QCheck2.Gen.(list_size (int_bound 60) step)
    play

(* -- On several domains ----------------------------------------------------- *)

type connection = {
  id : string;
  others : string list;  (* who was there before *)
  send : string -> string -> unit;  (* the id of the other one, and the data *)
  next : unit -> Yojson.Safe.t;
}

let enter flow =
  let buf = Eio.Buf_read.of_flow flow ~max_size:1_000_000 in
  let write text = Eio.Flow.copy_string text flow in
  (* All frames are shorter than 64 KiB. *)
  let next () =
    Alcotest.(check int) "a whole text" 0x81 (Eio.Buf_read.uint8 buf);
    let length =
      match Eio.Buf_read.uint8 buf with 126 -> Eio.Buf_read.BE.uint16 buf | short -> short
    in
    Yojson.Safe.from_string (Eio.Buf_read.take length buf)
  in
  write (handshake "a");
  let rec skip_head () = if Eio.Buf_read.line buf <> "" then skip_head () in
  skip_head ();
  let welcome = next () in
  let open Yojson.Safe.Util in
  { id = to_string (member "id" welcome);
    others = List.map (fun peer -> to_string (member "id" peer)) (to_list (member "peers" welcome));
    send = (fun receiver data -> write (signal_to receiver data));
    next }

(* [client connect] runs while a server with three domains serves [relay]. *)
let on_several_domains relay client =
  let time = 20. in
  Eio_main.run (fun env ->
    Eio.Switch.run @@ fun sw ->
    let stop, set_stop = Eio.Promise.create () in
    let address, set_address = Eio.Promise.create () in
    let result =
      Eio.Fiber.fork_promise ~sw (fun () ->
        Fun.protect ~finally:(Eio.Promise.resolve set_stop) @@ fun () ->
        Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) time @@ fun () ->
        let address = Eio.Promise.await address in
        Eio.Switch.run @@ fun sw ->
        client (fun () -> enter (Eio.Net.connect ~sw (Eio.Stdenv.net env) address)))
    in
    Kirin.run ~sw ~env ~port:0 ~stop ~on_ready:(Eio.Promise.resolve set_address)
      ~config:{ Kirin.default_config with domains = 3 }
      (app relay);
    Eio.Promise.await_exn result);
  check_rooms "nobody is there after the end" [] relay

let text_in name json = Yojson.Safe.Util.(to_string (member name json))

(* Everybody calls those who are there already, and answers those who come later. So
   everybody hears once from everybody else. *)
let everybody_calls_everybody () =
  let relay = Signaling.create () in
  let number_of_pages = 12 in
  let talk { others; send; next; id = _ } =
    List.iter (fun other -> send other {|"call"|}) others;
    let rec go ~there ~heard =
      if List.length heard < number_of_pages - 1 then begin
        let news = next () in
        match text_in "type" news with
        | "joined" -> go ~there:(text_in "id" news :: there) ~heard
        | "signal" ->
          let from = text_in "from" news in
          Alcotest.(check bool) "it is somebody who is there" true (List.mem from there);
          Alcotest.(check bool) "it was not heard before" false (List.mem from heard);
          if text_in "data" news = "call" then send from {|"answer"|};
          go ~there ~heard:(from :: heard)
        | other -> Alcotest.failf "a %s" other
      end
    in
    go ~there:others ~heard:[]
  in
  on_several_domains relay @@ fun connect ->
  Eio.Fiber.all (List.init number_of_pages (fun _ () -> talk (connect ())));
  check_rooms "all are there" [ ("a", number_of_pages) ] relay

(* More than the server and the system keep for somebody who does not read at first. *)
let a_lot_at_once () =
  let relay = Signaling.create () in
  let number_of_pages = 4 and number_of_messages = 100 in
  let data = Printf.sprintf "%S" filler in
  on_several_domains relay @@ fun connect ->
  let pages = List.init number_of_pages (fun _ -> connect ()) in
  let send_to_the_next i page () =
    let receiver = List.nth pages ((i + 1) mod number_of_pages) in
    for _ = 1 to number_of_messages do
      page.send receiver.id data
    done
  in
  let read page () =
    Kirin.Time_compat.sleep 0.2;
    let rec go left =
      if left > 0 then go (if text_in "type" (page.next ()) = "signal" then left - 1 else left)
    in
    go number_of_messages
  in
  Eio.Fiber.all (List.mapi send_to_the_next pages @ List.map read pages)

let () =
  let test_case name fn = Alcotest.test_case name `Quick fn in
  Alcotest.run "WebRTC signaling"
    [ ( "messages",
        [ test_case "a call" a_call; test_case "only for one" only_for_one;
          test_case "any data" any_data; test_case "ICE servers" ice_servers;
          test_case "ids that nobody can guess" ids_that_nobody_can_guess ] );
      ( "the end",
        [ test_case "ways to leave" ways_to_leave; test_case "the server stops" the_server_stops;
          test_case "one that does not read" one_that_does_not_read;
          test_case "news that nobody reads" news_that_nobody_reads;
          test_case "wrong messages" wrong_messages ] );
      ( "who may come",
        [ test_case "a full room" a_full_room;
          test_case "without a connection" without_a_connection;
          test_case "what nobody could read" what_nobody_could_read ] );
      ( "in any order",
        [ QCheck_alcotest.to_alcotest everybody_knows_who_is_there;
          test_case "everybody calls everybody, on several domains" everybody_calls_everybody;
          test_case "a lot at once, on several domains" a_lot_at_once ] ) ]
