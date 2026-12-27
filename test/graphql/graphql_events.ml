(* Somebody who has subscribed, at the other end of a connection. *)

module C = Test_client
module T = Test_responses

let next json = ("next", Graphql_support.compact json)
let complete = ("complete", "")
let heartbeat = ("heartbeat", "")

(* The names of the events in [text], and their data. *)
let read text =
  let after prefix line =
    if not (String.starts_with ~prefix line) then Alcotest.failf "no %S in %S" prefix text;
    String.sub line (String.length prefix) (String.length line - String.length prefix)
  in
  let rec read = function
    | [ "" ] -> []
    | ":" :: "" :: rest -> heartbeat :: read rest
    | name :: data :: "" :: rest -> (after "event: " name, after "data: " data) :: read rest
    | _ -> Alcotest.failf "a part of an event is missing: %S" text
  in
  read (String.split_on_char '\n' text)

type stream = {
  status : int;
  headers : (string * string) list;
  events : (string * string) list;
  has_ended : bool;  (* and was not cut *)
}

let or_fail = function Ok result -> result | Error why -> Alcotest.fail why

(* What has arrived until now. *)
let stream_of client =
  let received = C.received client in
  match T.find_from received "\r\n\r\n" 0 with
  | None -> Alcotest.failf "no response: %S" received
  | Some head_end ->
    let status, headers = or_fail (T.parse_head (String.sub received 0 head_end)) in
    let body = head_end + 4 in
    (* The end of a body with chunks, for one that does not have it yet. *)
    let text, _ = or_fail (T.dechunk (received ^ "0\r\n\r\n") body) in
    { status; headers; events = read text; has_ended = Result.is_ok (T.dechunk received body) }

let check_list = Alcotest.(check (list (pair string string)))
let check name expected client = check_list name expected (stream_of client).events
let check_ended name client = Alcotest.(check bool) name true (stream_of client).has_ended

(* One more client of [server], which subscribes with [document]. Like every browser, it
   takes gzip. *)
let subscribe (server : Test_served.t) document =
  let client = server.connect () in
  C.send client
    (C.request "/graphql" ~meth:"POST"
       ~headers:
         [ ("Content-Type", "application/json"); ("Accept", "text/event-stream");
           ("Accept-Encoding", "gzip, deflate, br") ]
       ~body:(Yojson.Safe.to_string (`Assoc [ ("query", `String document) ])));
  server.sleep 0.1;
  client
