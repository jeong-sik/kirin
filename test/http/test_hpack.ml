module Hpack = Kirin_http.Hpack
module Huffman = Kirin_http.Huffman
module Decoder = Hpack.Decoder
module Encoder = Hpack.Encoder

let of_hex hex =
  String.init
    (String.length hex / 2)
    (fun i -> Char.chr (int_of_string ("0x" ^ String.sub hex (2 * i) 2)))

let to_hex s =
  let byte c = Fmt.str "%02x" (Char.code c) in
  String.concat "" (List.map byte (List.of_seq (String.to_seq s)))

let decode ?(limit = 1_000_000) decoder block =
  Decoder.decode decoder ~limit block
  |> Result.map_error (function
       | Decoder.Malformed _ -> "malformed"
       | Too_large -> "too large")

let encode encoder fields =
  let out = Buffer.create 100 in
  Encoder.encode encoder out fields;
  Buffer.contents out

let fields = Alcotest.(list (pair string string))
let decoded = Alcotest.(result fields string)

(* The examples of RFC 7541, Appendix C. Each list has the blocks of one connection. *)

let requests =
  let get scheme path more =
    [ ":method", "GET"; ":scheme", scheme; ":path", path; ":authority", "www.example.com" ] @ more
  in
  [
    get "http" "/" [];
    get "http" "/" [ "cache-control", "no-cache" ];
    get "https" "/index.html" [ "custom-key", "custom-value" ];
  ]

let responses =
  let response status second more =
    [
      ":status", status;
      "cache-control", "private";
      "date", "Mon, 21 Oct 2013 20:13:" ^ second ^ " GMT";
      "location", "https://www.example.com";
    ]
    @ more
  in
  [
    response "302" "21" [];
    response "307" "21" [];
    response "200" "22"
      [
        "content-encoding", "gzip";
        "set-cookie", "foo=ASDJKHQKBZXOQWEOPIUAXQWEOIU; max-age=3600; version=1";
      ];
  ]

let examples () =
  let check name expected blocks =
    let decoder = Decoder.create () in
    List.iteri
      (fun i (fields, block) ->
        Alcotest.check decoded
          (Fmt.str "%s.%d" name (i + 1))
          (Ok fields)
          (decode decoder (of_hex block)))
      (List.combine expected blocks)
  in
  check "C.3" requests
    [
      "828684410f7777772e6578616d706c652e636f6d";
      "828684be58086e6f2d6361636865";
      "828785bf400a637573746f6d2d6b65790c637573746f6d2d76616c7565";
    ];
  check "C.4" requests
    [
      "828684418cf1e3c2e5f23a6ba0ab90f4ff";
      "828684be5886a8eb10649cbf";
      "828785bf408825a849e95ba97d7f8925a849e95bb8e8b4bf";
    ];
  (* These two have a table of 256 bytes, so that fields are forgotten. *)
  let table_of_256 = "3fe101" in
  check "C.5" responses
    [
      table_of_256
      ^ "4803333032580770726976617465611d4d6f6e2c203231204f637420323031332032303a31333a32312047\
         4d546e1768747470733a2f2f7777772e6578616d706c652e636f6d";
      "4803333037c1c0bf";
      "88c1611d4d6f6e2c203231204f637420323031332032303a31333a323220474d54c05a04677a6970773866\
       6f6f3d4153444a4b48514b425a584f5157454f50495541585157454f49553b206d61782d6167653d333630\
       303b2076657273696f6e3d31";
    ];
  check "C.6" responses
    [
      table_of_256
      ^ "488264025885aec3771a4b6196d07abe941054d444a8200595040b8166e082a62d1bff6e919d29ad171863\
         c78f0b97c8e9ae82ae43d3";
      "4883640effc1c0bf";
      "88c16196d07abe941054d444a8200595040b8166e084a62d1bffc05a839bd9ab77ad94e7821dd7f2e6c7b3\
       35dfdfcd5b3960d5af27087f3672c1ab270fb5291f9587316065c003ed4ee5b1063d5007";
    ]

(* What cannot be read *)

let malformed () =
  let check name block =
    Alcotest.check decoded name (Error "malformed") (decode (Decoder.create ()) (of_hex block))
  in
  check "field 0" "80";
  check "a field that nobody has sent" "be";
  check "a number without an end" "ffffffffffff01";
  check "a name is missing" "40";
  check "half a name" "40036162";
  check "a value is missing" "40026162";
  check "a table that is too large" "3fe21f";
  check "a table that changes behind a field" "8220";
  let named code = Fmt.str "00%02x%s00" (0x80 + (String.length code / 2)) code in
  Alcotest.check decoded "ones fill up a byte" (Ok [ "a", "" ])
    (decode (Decoder.create ()) (of_hex (named "1f")));
  check "zeros fill up a byte" (named "18");
  (* This character has 8 bits. *)
  check "a whole byte of ones" (named "f8ff");
  check "half a character" (named "fe");
  check "EOS in a text" (named "ffffffff");
  (* The first of the length says 127, and all others nothing. *)
  let with_length more = "0001617f" ^ more ^ String.concat "" (List.init 127 (fun _ -> "62")) in
  Alcotest.check decoded "a long number" (Ok [ "a", String.make 127 'b' ])
    (decode (Decoder.create ()) (of_hex (with_length "8080808000")));
  check "a number that is too long" (with_length "808080808000")

let cut_short () =
  let block = of_hex "828684418cf1e3c2e5f23a6ba0ab90f4ff" in
  let all = List.hd requests in
  for length = 0 to String.length block - 1 do
    match decode (Decoder.create ()) (String.sub block 0 length) with
    | Error "malformed" -> ()
    | Error other -> Alcotest.failf "%d bytes: %s" length other
    | Ok some ->
      Alcotest.check fields
        (Fmt.str "%d bytes" length)
        (List.filteri (fun i _ -> i < List.length some) all)
        some
  done

(* A block that is too large is decoded to the end: the next one refers to it. *)
let too_large () =
  let encoder = Encoder.create () and decoder = Decoder.create () in
  let long = String.make 1000 'x' in
  let three = [ "a", long; "b", long; "c", long ] in
  let size = List.fold_left (fun size field -> size + Hpack.size_of field) 0 three in
  Alcotest.(check int) "32 for each" (3 * 1033) size;
  Alcotest.check decoded "the first field is too large" (Error "too large")
    (decode decoder ~limit:1000 (encode encoder three));
  let again = encode encoder three in
  Alcotest.(check int) "nothing is sent twice" 3 (String.length again);
  Alcotest.check decoded "a byte too much" (Error "too large")
    (decode decoder ~limit:(size - 1) again);
  Alcotest.check decoded "just not too large" (Ok three) (decode decoder ~limit:size again)

(* Each byte of this block stands for 4,000. *)
let bomb () =
  let encoder = Encoder.create () and decoder = Decoder.create () in
  let long = "a", String.make 4000 'x' in
  let block = encode encoder [ long ] ^ String.make 60_000 '\xbe' in
  let before = Gc.allocated_bytes () in
  Alcotest.check decoded "too large" (Error "too large") (decode decoder ~limit:65_536 block);
  Alcotest.(check bool) "it does not cost much" true (Gc.allocated_bytes () -. before < 10e6);
  Alcotest.check decoded "it goes on" (Ok [ long ]) (decode decoder "\xbe")

(* §4.1 and §4.4, to the byte. Only one side is asked: when both forget a field that they
   should have, they still understand each other. *)
let full_to_the_byte () =
  let decoder = Decoder.create () in
  let check name block expected = Alcotest.check decoded name expected (decode decoder block) in
  let remembered (name, value) =
    let text s = String.make 1 (Char.chr (String.length s)) ^ s in
    "\x40" ^ text name ^ text value
  in
  let a = "a", "1" and b = "b", "2" and longer = "c", "34" in
  Alcotest.(check int) "bytes for each" 34 (Hpack.size_of a);
  check "a table of 68 bytes" ("\x3f\x25" ^ remembered a ^ remembered b) (Ok [ a; b ]);
  check "has both" "\xbe\xbf" (Ok [ b; a ]);
  check "a table of 34 bytes" "\x3f\x03\xbe" (Ok [ b ]);
  check "one that is as large" (remembered a) (Ok [ a ]);
  check "has a place" "\xbe" (Ok [ a ]);
  check "one that is larger" (remembered longer) (Ok [ longer ]);
  check "leaves nothing there" "\xbe" (Error "malformed")

(* What is sent *)

(* They would push out those that do. *)
let values_that_do_not_come_again () =
  let encoder = Encoder.create () in
  let vary = "vary", "accept" in
  ignore (encode encoder [ vary ]);
  for i = 1 to 200 do
    [ "age"; "content-length"; "content-range"; "date"; "etag"; "last-modified"; "location" ]
    |> List.map (fun name -> name, string_of_int i)
    |> encode encoder
    |> (ignore : string -> unit)
  done;
  Alcotest.(check string) "one that does is still there" "be" (to_hex (encode encoder [ vary ]))

let what_is_remembered () =
  let encoder = Encoder.create () in
  let check name field expected =
    Alcotest.(check string) name expected (to_hex (encode encoder [ field ]))
  in
  check "known from the start" (":status", "200") "88";
  check "new" ("vary", "accept") "7b8419085ad3";
  check "again" ("vary", "accept") "be";
  check "a new name" ("x", "y") "4001780179";
  check "again, too" ("vary", "accept") "bf";
  List.iter
    (fun name ->
      check (name ^ " of a cookie: nobody may remember it") ("set-cookie", "a=1") "1f28821c01";
      check (name ^ " of a length: it does not come again") ("content-length", "12") "0f0d023132")
    [ "the first"; "the second" ];
  check "still the same" ("vary", "accept") "bf"

let size_of_the_table () =
  let encoder = Encoder.create () in
  let vary = "vary", "accept" in
  let check name expected =
    Alcotest.(check string) name expected (to_hex (encode encoder [ vary ]))
  in
  let new_field = "7b8419085ad3" in
  check "new" new_field;
  Encoder.set_table_size encoder 0;
  check "nothing can be remembered" "200f2c8419085ad3";
  check "that is said once" "0f2c8419085ad3";
  Encoder.set_table_size encoder 100;
  check "100 bytes" ("3f45" ^ new_field);
  check "again" "be";
  Encoder.set_table_size encoder 10;
  Encoder.set_table_size encoder 65_536;
  check "smaller for a moment, and not larger than ours" ("2a3fe11f" ^ new_field);
  Encoder.set_table_size encoder 4096;
  check "no change" "be"

let texts =
  QCheck2.Test.make ~name:"a text is the same after its code" ~count:1000
    ~print:(Fmt.str "%S")
    QCheck2.Gen.(string_size ~gen:char (int_range 0 300))
    (fun text ->
      let out = Buffer.create 100 in
      Buffer.add_char out 'x';
      Huffman.encode out text;
      let code = Buffer.contents out in
      let length = String.length code - 1 in
      Huffman.length text = length
      && Huffman.decode (code ^ "y") ~from:1 ~length = Some text)

type step =
  | Block of Hpack.field list
  | Table_size of int

let print_step = function
  | Block fields -> Fmt.str "Block %a" Fmt.(Dump.list (Dump.pair Dump.string Dump.string)) fields
  | Table_size size -> Fmt.str "Table_size %d" size

let steps =
  let open QCheck2.Gen in
  let one_of values = map (List.nth values) (int_bound (List.length values - 1)) in
  let name =
    one_of
      [
        ":status"; "vary"; "set-cookie"; "content-length"; "cache-control"; "x"; "y"; "x-long-name";
      ]
  in
  let text most = string_size ~gen:char (int_range 0 most) in
  let value =
    oneof [ one_of [ ""; "200"; "a"; "b"; "text/html" ]; one_of [ "a"; "b" ]; text 100; text 5000 ]
  in
  let block = map (fun fields -> Block fields) (list_size (int_range 0 8) (pair name value)) in
  let table_size = map (fun size -> Table_size size) (oneof [ int_bound 200; int_bound 5000 ]) in
  list_size (int_range 1 30) (oneof [ block; block; block; table_size ])

(* Both sides forget the same fields at the same time, or the numbers stand for
   something else at once. *)
let both_sides =
  QCheck2.Test.make ~name:"both sides remember the same" ~count:500
    ~print:(fun steps -> String.concat "\n" (List.map print_step steps))
    steps
    (fun steps ->
      let encoder = Encoder.create () and decoder = Decoder.create () in
      List.for_all
        (function
          | Table_size size -> Encoder.set_table_size encoder size; true
          | Block fields -> decode decoder (encode encoder fields) = Ok fields)
        steps)

let anything =
  let open QCheck2.Gen in
  let of_an_encoder =
    map
      (fun steps ->
        let encoder = Encoder.create () in
        let block = function
          | Block fields -> encode encoder fields
          | Table_size size -> Encoder.set_table_size encoder size; ""
        in
        String.concat "" (List.map block steps))
      steps
  in
  let changed =
    map3
      (fun block place byte ->
        if block = "" then ""
        else String.mapi (fun i c -> if i = place mod String.length block then byte else c) block)
      of_an_encoder nat char
  in
  QCheck2.Test.make ~name:"any bytes have a result" ~count:2000
    ~print:(fun block -> to_hex block)
    (oneof [ string_size ~gen:char (int_range 0 200); changed ])
    (fun block ->
      let decoder = Decoder.create () in
      match Decoder.decode decoder ~limit:10_000 block with
      | Ok fields -> List.fold_left (fun size f -> size + Hpack.size_of f) 0 fields <= 10_000
      | Error (Malformed _ | Too_large) -> true)

let tests =
  [
    Alcotest.test_case "the examples of the RFC" `Quick examples;
    Alcotest.test_case "malformed" `Quick malformed;
    Alcotest.test_case "cut short" `Quick cut_short;
    Alcotest.test_case "too large" `Quick too_large;
    Alcotest.test_case "a bomb" `Quick bomb;
    Alcotest.test_case "full to the byte" `Quick full_to_the_byte;
    Alcotest.test_case "what is remembered" `Quick what_is_remembered;
    Alcotest.test_case "values that do not come again" `Quick values_that_do_not_come_again;
    Alcotest.test_case "the size of the table" `Quick size_of_the_table;
    QCheck_alcotest.to_alcotest texts;
    QCheck_alcotest.to_alcotest both_sides;
    QCheck_alcotest.to_alcotest anything;
  ]
