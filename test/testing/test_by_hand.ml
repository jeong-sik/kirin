(* Servers that the test plays itself, and what a client makes of them. *)

module T = Kirin_testing
module Client = Kirin_client

let shop = "http://shop.example"
let bank = "https://bank.example"
let says text flow = Eio.Flow.copy_string text flow
let a_page = "HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nhello"
let get t origin = Client.get (T.client t) origin

let reason =
  Alcotest.testable
    (Fmt.of_to_string (fun reason -> Client.Error.to_string { reason; sent = true }))
    ( = )

let check name expected got =
  let page (response : string Client.response) =
    Http.Status.to_int response.status, response.body
  in
  let why (error : Client.Error.t) = error.reason in
  Alcotest.(check (result (pair int string) reason)) name expected
    (Result.map_error why (Result.map page got))

let hello = Ok (200, "hello")
let lost = Error Client.Error.Connection_lost
let too_late = Error (Client.Error.Timed_out Whole)

(* What a client gets. *)
let played origin play =
  T.run @@ fun t ->
  T.serve_by_hand t origin play;
  get t origin

let what_it_says () =
  List.iter
    (fun origin ->
      let check name expected text =
        check (origin ^ ": " ^ name) expected (played origin (says text))
      in
      check "all of it" hello a_page;
      check "a part of it" lost "HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nhel";
      check "nothing" lost "";
      check "no HTTP" (Error (Bad_response (Head Bad_status_line))) "Welcome\r\n\r\n";
      check "no chunk" (Error (Bad_response Chunk))
        "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\nWelcome\r\n")
    [ shop; bank ]

(* Without a length the body goes on until the connection ends. *)
let goodbyes () =
  let text = "HTTP/1.1 200 OK\r\n\r\nhello" in
  let politely flow =
    says text flow;
    Eio.Flow.shutdown flow `Send
  in
  check "with a goodbye" hello (played bank politely);
  check "without one" lost (played bank (says text));
  check "HTTP alone has none" hello (played shop (says text))

let never () =
  T.run @@ fun t ->
  let is_first = ref true in
  T.serve_by_hand t shop (fun flow ->
    if !is_first then begin
      is_first := false;
      Eio.Fiber.await_cancel ()
    end
    else says a_page flow);
  let waiting = Eio.Fiber.fork_promise ~sw:(T.switch t) (fun () -> get t shop) in
  T.sleep t 1.;
  check "others do not wait for it" hello (get t shop);
  check "there is no answer" too_late (Eio.Promise.await_exn waiting)

(* [play], and how it has ended. *)
let noting ending play flow =
  try play flow
  with exn ->
    (ending :=
       match exn with
       | End_of_file -> "End_of_file"
       | Eio.Io _ -> "Eio.Io"
       | Eio.Cancel.Cancelled _ -> "Cancelled"
       | exn -> Printexc.to_string exn);
    raise exn

let check_ending name expected ending = Alcotest.(check string) name expected !ending

let clients_that_leave () =
  T.run @@ fun t ->
  let ending = ref "" and requests = ref [] in
  let answer flow =
    let reader = Eio.Buf_read.of_flow flow ~max_size:10_000 in
    while true do
      requests := !requests @ [ Eio.Buf_read.line reader ];
      while Eio.Buf_read.line reader <> "" do
        ()
      done;
      says a_page flow
    done
  in
  T.serve_by_hand t bank (noting ending answer);
  let client = T.client t in
  check "the first request" hello (Client.get client (bank ^ "/a"));
  check "the second one" hello (Client.get client (bank ^ "/b"));
  Alcotest.(check (list string)) "it can read them" [ "GET /a HTTP/1.1"; "GET /b HTTP/1.1" ]
    !requests;
  T.sleep t 60.;
  check_ending "an idle client leaves" "End_of_file" ending;
  let drip flow =
    says "HTTP/1.1 200 OK\r\nContent-Length: 1000\r\n\r\n" flow;
    while true do
      T.sleep t 1.;
      says "x" flow
    done
  in
  T.serve_by_hand t shop (noting ending drip);
  check "a page that takes too long" too_late (Client.get client shop);
  T.sleep t 2.;
  check_ending "nobody takes the rest" "Eio.Io" ending

let stopping () =
  T.run @@ fun t ->
  let ending = ref "" in
  T.serve_by_hand t bank (noting ending (fun _ -> Eio.Fiber.await_cancel ()));
  let waiting = Eio.Fiber.fork_promise ~sw:(T.switch t) (fun () -> get t bank) in
  T.sleep t 1.;
  let before = T.now t in
  T.stop t bank;
  Alcotest.(check (float 1e-6)) "at once" before (T.now t);
  check_ending "whatever it was doing" "Cancelled" ending;
  check "for the client" lost (Eio.Promise.await_exn waiting);
  T.serve t bank (fun _ -> Kirin.text "hello");
  check "a handler in its place" hello (get t bank)

exception Mistake

let mistakes () =
  Alcotest.check_raises "the test fails" Mistake (fun () ->
    T.run @@ fun t ->
    T.serve_by_hand t shop (fun _ -> raise Mistake);
    ignore (get t shop : (_, _) result);
    T.sleep t 1.;
    Alcotest.fail "the test goes on")

let tests =
  [
    "what it says", `Quick, what_it_says;
    "goodbyes", `Quick, goodbyes;
    "an answer that never comes", `Quick, never;
    "clients that leave", `Quick, clients_that_leave;
    "stopping", `Quick, stopping;
    "a mistake of the test", `Quick, mistakes;
  ]
