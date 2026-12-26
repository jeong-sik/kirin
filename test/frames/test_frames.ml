(* The client's side of a WebSocket connection. It has a codec of its own: a
   mistake in that of the library cannot hide behind itself. *)

type opcode = Continuation | Text | Binary | Close | Ping | Pong

let opcodes = [ Continuation, 0; Text, 1; Binary, 2; Close, 8; Ping, 9; Pong, 10 ]
let mask = "\x12\x34\x56\x78"

(* RFC 6455 §5.2. [bits] is FIN and the three reserved bits. *)
let raw_frame ?(bits = 0x80) ?(masked = true) opcode payload =
  let b = Buffer.create (String.length payload + 14) in
  let mask_bit = if masked then 0x80 else 0 in
  let length = String.length payload in
  Buffer.add_uint8 b (bits lor opcode);
  if length < 126 then Buffer.add_uint8 b (mask_bit lor length)
  else if length < 65536 then begin
    Buffer.add_uint8 b (mask_bit lor 126);
    Buffer.add_uint16_be b length
  end
  else begin
    Buffer.add_uint8 b (mask_bit lor 127);
    Buffer.add_int64_be b (Int64.of_int length)
  end;
  if masked then begin
    Buffer.add_string b mask;
    String.iteri
      (fun i c -> Buffer.add_uint8 b (Char.code c lxor Char.code mask.[i land 3]))
      payload
  end
  else Buffer.add_string b payload;
  Buffer.contents b

let frame ?bits ?masked opcode payload = raw_frame ?bits ?masked (List.assoc opcode opcodes) payload

(* More of the message follows. *)
let first_part opcode payload = frame ~bits:0 opcode payload

let code n = Printf.sprintf "%c%c" (Char.chr (n lsr 8)) (Char.chr (n land 255))

let after_the_head c =
  let received = Test_client.received c in
  match Test_responses.find_from received "\r\n\r\n" 0 with
  | None -> Alcotest.failf "no response: %S" received
  | Some i -> String.sub received (i + 4) (String.length received - i - 4)

type seen = Frame of opcode * string | Part_of_a_frame of int  (* bytes *)

let pp_seen ppf = function
  | Part_of_a_frame n -> Fmt.pf ppf "%d bytes of a frame" n
  | Frame (opcode, payload) ->
    let name =
      match opcode with
      | Continuation -> "Continuation" | Text -> "Text" | Binary -> "Binary" | Close -> "Close"
      | Ping -> "Ping" | Pong -> "Pong"
    in
    if String.length payload < 100 then Fmt.pf ppf "%s %S" name payload
    else Fmt.pf ppf "%s of %d bytes" name (String.length payload)

(* What the server has sent. It does not split messages, never masks, and uses
   the shortest form of a length. *)
let seen c =
  let bytes = after_the_head c in
  let rec go at acc =
    let left = String.length bytes - at in
    let cut () = List.rev (Part_of_a_frame left :: acc) in
    if left = 0 then List.rev acc
    else if left < 2 then cut ()
    else
      let first = Char.code bytes.[at] and short = Char.code bytes.[at + 1] in
      let opcode =
        match List.find_opt (fun (_, n) -> first = 0x80 lor n) opcodes with
        | Some (opcode, _) -> opcode
        | None -> Alcotest.failf "a frame begins with %#x" first
      in
      let header = match short with 126 -> 4 | 127 -> 10 | _ -> 2 in
      if left < header then cut ()
      else
        let length =
          match short with
          | 126 -> String.get_uint16_be bytes (at + 2)
          | 127 -> Int64.to_int (String.get_int64_be bytes (at + 2))
          | n when n < 126 -> n
          | n -> Alcotest.failf "the length is %#x" n
        in
        let shortest = if length < 126 then 2 else if length < 65536 then 4 else 10 in
        Alcotest.(check int) "the shortest form of the length" shortest header;
        if left < header + length then cut ()
        else
          go (at + header + length)
            (Frame (opcode, String.sub bytes (at + header) length) :: acc)
  in
  go 0 []

let is_control = function
  | Frame ((Ping | Pong), _) -> true
  | Frame ((Continuation | Text | Binary | Close), _) | Part_of_a_frame _ -> false

let frames = Alcotest.(list (testable pp_seen ( = )))
let check_seen name expected c = Alcotest.check frames name expected (seen c)

(* The key is the one of RFC 6455 §1.3. *)
let fields =
  [ "Upgrade", "websocket"; "Connection", "Upgrade";
    "Sec-WebSocket-Key", "dGhlIHNhbXBsZSBub25jZQ=="; "Sec-WebSocket-Version", "13" ]

let without name = List.filter (fun (n, _) -> n <> name) fields
let but name values = without name @ List.map (fun value -> name, value) values

let ask ?(meth = "GET") ?(target = "/") ?(version = "1.1") ?(host = "example.com") fields =
  let lines =
    Printf.sprintf "%s %s HTTP/%s" meth target version
    :: ("Host: " ^ host)
    :: List.map (fun (name, value) -> name ^ ": " ^ value) fields
  in
  String.concat "\r\n" lines ^ "\r\n\r\n"
