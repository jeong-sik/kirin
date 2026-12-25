(* One loopback connection to a Kirin server, for tests that speak HTTP on a
   real socket. *)

(* Pending connections the listening socket queues. *)
let listen_backlog = 8

(* How long a test waits for the server before it fails. *)
let client_timeout_s = 5.0

(* More than any answer a test reads. *)
let max_answer_size = 64 * 1024 * 1024

(* [with_connection ?config routes f] serves [routes] on a loopback port,
   opens one connection to it and returns [f ~clock flow]; the server stops
   when [f] returns.

   The socket is listening before the server and [f] start, so [f] cannot
   connect too early. A server that listens in its own fiber, as
   [Kirin.Server.run] does, can lose that race: on eio_linux,
   [Eio.Net.listen] suspends the fiber that calls it. *)
let with_connection ?(config = Kirin.Server.default_config) routes f =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  Eio.Switch.run @@ fun sw ->
  let socket =
    Eio.Net.listen net ~sw ~backlog:listen_backlog (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let addr = Eio.Net.listening_addr socket in
  Eio.Fiber.first
    (fun () ->
      Kirin.Server.serve ~config ~env ~socket routes;
      Alcotest.fail "the server stopped before the client finished")
    (fun () -> f ~clock:(Eio.Stdenv.clock env) (Eio.Net.connect ~sw net addr))

(* Writes [wire] on one connection and returns everything the server sends
   until it closes the connection. Fails after [client_timeout_s] seconds. *)
let exchange ?config routes wire =
  with_connection ?config routes @@ fun ~clock flow ->
  Eio.Flow.copy_string wire flow;
  let received = Buffer.create 1024 in
  let rec read_all chunk =
    match Eio.Flow.single_read flow chunk with
    | n ->
      Buffer.add_string received (Cstruct.to_string ~len:n chunk);
      if Buffer.length received > max_answer_size then
        Alcotest.failf "the answer is longer than %d bytes" max_answer_size;
      read_all chunk
    (* A server that closes with request bytes still unread resets the
       connection. *)
    | exception (End_of_file | Eio.Io (Eio.Net.E (Eio.Net.Connection_reset _), _)) -> ()
  in
  match
    Eio.Time.with_timeout clock client_timeout_s (fun () ->
      Ok (read_all (Cstruct.create 65536)))
  with
  | Ok () -> Buffer.contents received
  | Error `Timeout ->
    let got = Buffer.contents received in
    Alcotest.failf "the server kept the connection open for %.0fs after %d bytes: %S"
      client_timeout_s (String.length got)
      (String.sub got 0 (min 400 (String.length got)))

(* The body of a response, by how the client found its end (RFC 9112 §6.3). *)
type body =
  | No_body  (* an answer to HEAD, or a 1xx, 204 or 304 *)
  | Sized of string
  | Chunked of string
  | Until_close of string

type response = { status : int; headers : (string * string) list; body : body }

let header name r = List.assoc_opt name r.headers
let body r = match r.body with No_body -> "" | Sized s | Chunked s | Until_close s -> s

let find_from s needle from =
  let n = String.length needle in
  let rec at i =
    if i + n > String.length s then None
    else if String.sub s i n = needle then Some i
    else at (i + 1)
  in
  at from

let contains s needle = Option.is_some (find_from s needle 0)

(* The payload of a chunked body that starts at [pos], and the position after
   its last chunk; an [Error] says what is missing. *)
let dechunk out pos =
  let buf = Buffer.create 64 in
  let rec chunk pos =
    match find_from out "\r\n" pos with
    | None -> Error "the chunked body ends without its last chunk"
    | Some line_end -> (
      let data = line_end + 2 in
      match int_of_string_opt ("0x" ^ String.sub out pos (line_end - pos)) with
      | None -> Error "bad chunk size"
      | Some 0 when data + 2 <= String.length out -> Ok (Buffer.contents buf, data + 2)
      | Some n when n > 0 && data + n + 2 <= String.length out ->
        Buffer.add_substring buf out data n;
        chunk (data + n + 2)
      | Some _ -> Error "the chunked body ends inside a chunk")
  in
  chunk pos

let parse_head head =
  match String.split_on_char '\n' head |> List.map String.trim with
  | [] -> Error "no status line"
  | status_line :: lines -> (
    let field line =
      Option.map
        (fun i ->
          ( String.lowercase_ascii (String.sub line 0 i),
            String.trim (String.sub line (i + 1) (String.length line - i - 1)) ))
        (String.index_opt line ':')
    in
    match String.split_on_char ' ' status_line with
    | "HTTP/1.1" :: code :: _ when Option.is_some (int_of_string_opt code) ->
      Ok (int_of_string code, List.filter_map field lines)
    | _ -> Error (Printf.sprintf "bad status line %S" status_line))

(* The responses in [out], one after another, as a client splits them that
   sent requests with the methods [meths], in order; a request past the end
   of [meths] is a GET. [Error] when a response is cut short or its framing
   is contradictory, with the responses before it. *)
let parse_responses ?(meths = []) out =
  let rec go pos meths acc =
    if pos >= String.length out then Ok (List.rev acc)
    else
      let fail why = Error (List.rev acc, why) in
      match find_from out "\r\n\r\n" pos with
      | None -> fail (Printf.sprintf "no end of headers in %S" (String.sub out pos (String.length out - pos)))
      | Some head_end -> (
        let start = head_end + 4 in
        match parse_head (String.sub out pos (head_end - pos)) with
        | Error why -> fail why
        | Ok (status, headers) -> (
          let next_meths = match meths with [] -> [] | _ :: rest -> rest in
          let continue body next = go next next_meths ({ status; headers; body } :: acc) in
          let is_head = match meths with "HEAD" :: _ -> true | _ -> false in
          let fields name = List.filter (fun (n, _) -> n = name) headers |> List.map snd in
          if is_head || status < 200 || status = 204 || status = 304 then continue No_body start
          else
            match fields "transfer-encoding", fields "content-length" with
            | [ "chunked" ], [] -> (
              match dechunk out start with
              | Ok (body, next) -> continue (Chunked body) next
              | Error why -> fail why)
            | [], [ length ] -> (
              match int_of_string_opt length with
              | Some n when start + n <= String.length out ->
                continue (Sized (String.sub out start n)) (start + n)
              | Some n ->
                fail
                  (Printf.sprintf "%d of %d bytes of the body arrived"
                     (String.length out - start) n)
              | None -> fail (Printf.sprintf "bad Content-Length %S" length))
            | [], [] ->
              continue
                (Until_close (String.sub out start (String.length out - start)))
                (String.length out)
            | tes, lengths ->
              fail
                (Printf.sprintf "contradictory framing: Transfer-Encoding [%s], Content-Length [%s]"
                   (String.concat "; " tes) (String.concat "; " lengths))))
  in
  go 0 meths []

(* As [parse_responses], failing the test when [out] is not a sequence of
   whole responses. *)
let responses ?meths out =
  match parse_responses ?meths out with
  | Ok rs -> rs
  | Error (whole, why) ->
    Alcotest.failf "after %d whole responses: %s" (List.length whole) why

let only_response ?meths out =
  match responses ?meths out with
  | [ r ] -> r
  | rs -> Alcotest.failf "expected one response, got %d" (List.length rs)

(* A connection whose client does what the test says, on a clock the test
   moves: how the server treats a slow client then depends on neither the size
   of the socket buffers nor the speed of the machine. When the server waits
   for something that does not come, the mock backend raises
   [Deadlock_detected] and the test fails at once. *)
module Scripted = struct
  (* Eio's socket providers have these two since 1.4. Their types leave
     [Eio.Net.Sockopt] out, so that they compile with Eio 1.3 as well, which
     does not have it. *)
  module No_options = struct
    let setsockopt _ _ _ = ()
    let getsockopt _ _ = Alcotest.fail "a scripted socket has no options to read"
  end

  type from_client = Bytes of string | Left

  type t = {
    incoming : from_client Eio.Stream.t;
    mutable unread : string;  (* what the server has not read of the last [Bytes] *)
    mutable bytes_read : int;  (* by the server, since the connection opened *)
    allowance : int Eio.Stream.t;  (* how many bytes the client takes next *)
    received : Buffer.t;
    clock : Eio_mock.Clock.t;
    sw : Eio.Switch.t;
    closed : unit Eio.Promise.t;
    close : unit Eio.Promise.u;
  }

  module Connection = struct
    include No_options

    type nonrec t = t
    type tag = [ `Generic ]

    let read_methods = []

    let rec single_read t dst =
      if t.unread <> "" then begin
        let len = min (Cstruct.length dst) (String.length t.unread) in
        Cstruct.blit_from_string t.unread 0 dst 0 len;
        t.unread <- String.sub t.unread len (String.length t.unread - len);
        t.bytes_read <- t.bytes_read + len;
        len
      end
      else
        match Eio.Stream.take t.incoming with
        | Bytes bytes ->
          t.unread <- bytes;
          single_read t dst
        | Left ->
          (* Every later read says so too. *)
          Eio.Stream.add t.incoming Left;
          raise End_of_file

    let single_write t bufs =
      let data = Cstruct.concat bufs in
      let len = min (Eio.Stream.take t.allowance) (Cstruct.length data) in
      Buffer.add_string t.received (Cstruct.to_string ~len data);
      len

    let copy t ~src = Eio.Flow.Pi.simple_copy ~single_write t ~src
    let shutdown _ _ = ()
    let close t = ignore (Eio.Promise.try_resolve t.close () : bool)
  end

  let address port = `Tcp (Eio.Net.Ipaddr.V4.loopback, port)

  (* Accepts the one connection, then waits. *)
  module Listener = struct
    include No_options

    type nonrec t = t option ref
    type tag = [ `Generic ]

    let accept t ~sw:_ =
      match !t with
      | None -> Eio.Fiber.await_cancel ()
      | Some connection ->
        t := None;
        ( Eio.Resource.T (connection, Eio.Net.Pi.stream_socket (module Connection)),
          address 2 )

    let close _ = ()
    let listening_addr _ = address 1
  end

  (* [with_client ?config routes request f] serves one client that has sent
     [request], and returns [f client]. The client takes nothing yet. *)
  let with_client ?(config = Kirin.Server.default_config) routes request f =
    let clock = Eio_mock.Clock.make () in
    let env = object method clock = clock end in
    Eio_mock.Backend.run @@ fun () ->
    Eio.Switch.run @@ fun sw ->
    let closed, close = Eio.Promise.create () in
    let t =
      { incoming = Eio.Stream.create max_int; unread = request; bytes_read = 0;
        allowance = Eio.Stream.create 0; received = Buffer.create 1024; clock; sw;
        closed; close }
    in
    let socket =
      Eio.Resource.T (ref (Some t), Eio.Net.Pi.listening_socket (module Listener))
    in
    Eio.Fiber.first
      (fun () ->
        Kirin.Server.serve ~config ~env ~socket routes;
        Alcotest.fail "the server stopped before the client finished")
      (fun () -> f t)

  (* More fiber switches than the server makes before it waits again. *)
  let settling_yields = 200

  (* Lets the server run until it waits for the client or for the clock. *)
  let settle () = for _ = 1 to settling_yields do Eio.Fiber.yield () done

  (* Lets [seconds] pass. *)
  let wait t seconds =
    settle ();
    Eio_mock.Clock.set_time t.clock (Eio.Time.now t.clock +. seconds);
    settle ()

  (* Takes at most [bytes] bytes, then lets [seconds] pass. *)
  let take t ~bytes ~seconds =
    Eio.Stream.add t.allowance bytes;
    (* The server's writer runs, and accounts for what was taken. *)
    Eio.Fiber.yield ();
    Eio_mock.Clock.set_time t.clock (Eio.Time.now t.clock +. seconds)

  (* From now on the client takes whatever the server writes. *)
  let take_everything t =
    Eio.Fiber.fork_daemon ~sw:t.sw (fun () ->
      while true do Eio.Stream.add t.allowance max_int done;
      `Stop_daemon)

  let send t bytes = Eio.Stream.add t.incoming (Bytes bytes)

  (* The client closes its end of the connection. *)
  let leave t = Eio.Stream.add t.incoming Left

  let received t = Buffer.contents t.received
  let bytes_read t = t.bytes_read
  let is_closed t = Eio.Promise.is_resolved t.closed
  let await_closed t = Eio.Promise.await t.closed
end
