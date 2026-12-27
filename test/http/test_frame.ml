module Frame = Kirin_http.Frame

let of_hex = Test_hpack.of_hex
let to_hex = Test_hpack.to_hex

(* The payload is in the middle of other bytes, as it is in the buffer of a
   connection. *)
let read bytes =
  let all = Cstruct.of_string ("before" ^ bytes ^ "after") in
  let frame = Cstruct.sub all 6 (String.length bytes) in
  let header = Frame.header frame in
  header, Frame.parse header (Cstruct.shift frame Frame.header_size)

let written fn =
  let out = Buffer.create 100 in
  fn out;
  Buffer.contents out

let print_setting ppf : Frame.setting -> unit = function
  | Header_table_size n -> Fmt.pf ppf "table %d" n
  | Enable_push allowed -> Fmt.pf ppf "push %b" allowed
  | Max_concurrent_streams n -> Fmt.pf ppf "streams %d" n
  | Initial_window_size n -> Fmt.pf ppf "window %d" n
  | Max_frame_size n -> Fmt.pf ppf "frame %d" n
  | Max_header_list_size n -> Fmt.pf ppf "fields %d" n

let print ppf : Frame.t -> unit = function
  | Data_of { data; ends_stream } ->
    Fmt.pf ppf "data %S%s" (Cstruct.to_string data) (if ends_stream then ", the end" else "")
  | Fields { block; ends_stream; ends_block } ->
    Fmt.pf ppf "fields %S%s%s" (Cstruct.to_string block)
      (if ends_block then "" else ", and more")
      (if ends_stream then ", the end" else "")
  | More_fields { block; ends_block } ->
    Fmt.pf ppf "more fields %S%s" (Cstruct.to_string block)
      (if ends_block then "" else ", and more")
  | Reset code -> Fmt.pf ppf "reset %a" Frame.pp_code code
  | Settings_of settings ->
    Fmt.pf ppf "settings: %a" Fmt.(list ~sep:(any ", ") print_setting) settings
  | Settings_acknowledged -> Fmt.string ppf "settings acknowledged"
  | Ping_with data -> Fmt.pf ppf "ping %S" data
  | Ping_answered -> Fmt.string ppf "ping answered"
  | Going_away { last; code } -> Fmt.pf ppf "going away after %d: %a" last Frame.pp_code code
  | Window n -> Fmt.pf ppf "window %d" n
  | Nothing -> Fmt.string ppf "nothing"

let print_error ppf { Frame.whole_connection; code; why = _ } =
  Fmt.pf ppf "%s: %a" (if whole_connection then "connection" else "stream") Frame.pp_code code

let result = function
  | Ok frame -> Fmt.str "%a" print frame
  | Error error -> Fmt.str "%a" print_error error

let check_allowed ?(expected = "allowed") name result =
  Alcotest.(check string) name expected
    (match result with
     | Ok () -> "allowed"
     | Error error -> Fmt.str "%a" print_error error)

(* A frame from its header, without the length, and its payload. *)
let frame head payload =
  let payload = of_hex (String.concat "" (String.split_on_char ' ' payload)) in
  of_hex (Fmt.str "%06x%s" (String.length payload) head) ^ payload

let check name head payload expected =
  Alcotest.(check string) name expected (result (snd (read (frame head payload))))

let frames () =
  check "data" "000000000001" "6162" {|data "ab"|};
  check "the last data" "000100000001" "6162" {|data "ab", the end|};
  check "no data" "000100000001" "" {|data "", the end|};
  check "with padding" "000800000001" "0261620000" {|data "ab"|};
  check "only padding" "000800000001" "020000" {|data ""|};
  check "fields" "010500000001" "82" {|fields "\130", the end|};
  check "a part of them" "010000000001" "82" {|fields "\130", and more|};
  check "with a priority" "012400000001" "000000031082" {|fields "\130"|};
  check "with padding and a priority" "012c00000001" "0100000003108200" {|fields "\130"|};
  check "more fields" "090000000001" "82" {|more fields "\130", and more|};
  check "the last ones" "090400000001" "82" {|more fields "\130"|};
  check "a priority" "020000000001" "0000000310" "nothing";
  check "a reset" "030000000001" "00000008" "reset CANCEL";
  check "for a reason of its own" "030000000001" "000000ff" "reset error 255";
  check "settings" "040000000000"
    "000100000000 000200000001 000300000064 00040000ffff 000500004000 000600010000"
    "settings: table 0, push true, streams 100, window 65535, frame 16384, fields 65536";
  check "one that nobody knows" "040000000000" "00ff00000001000300000064" "settings: streams 100";
  check "settings acknowledged" "040100000000" "" "settings acknowledged";
  check "a ping" "060000000000" "6162636465666768" {|ping "abcdefgh"|};
  check "its answer" "060100000000" "6162636465666768" "ping answered";
  check "going away" "070000000000" "000000050000000b6f6f7073"
    "going away after 5: ENHANCE_YOUR_CALM";
  check "a window" "080000000001" "00000001" "window 1";
  check "that of the connection" "080000000000" "7fffffff" "window 2147483647";
  check "a kind that nobody knows" "ff0000000001" "616263" "nothing";
  (* RFC 9113 §4.1: a flag without a meaning, and the reserved bit *)
  check "flags without a meaning" "00f600000001" "6162" {|data "ab"|};
  check "the reserved bit of a window" "080000000001" "80000001" "window 1"

let errors () =
  let connection = "connection: PROTOCOL_ERROR" and size = "connection: FRAME_SIZE_ERROR" in
  check "data for the connection" "000000000000" "6162" connection;
  check "fields for the connection" "010400000000" "82" connection;
  check "more fields for the connection" "090400000000" "82" connection;
  check "a priority for the connection" "020000000000" "0000000310" connection;
  check "a reset of the connection" "030000000000" "00000008" connection;
  check "settings for a stream" "040000000001" "" connection;
  check "a ping for a stream" "060000000001" "6162636465666768" connection;
  check "going away from a stream" "070000000001" "0000000000000000" connection;
  check "a promise" "050400000001" "0000000282" connection;
  check "nothing but padding" "000800000001" "03000000" "data \"\"";
  check "more padding than bytes" "000800000001" "04000000" connection;
  check "more padding than fields" "010c00000001" "0282" connection;
  check "padding without its length" "000800000001" "" size;
  check "half a priority in front of fields" "012400000001" "00000003" size;
  check "a priority that is too short" "020000000001" "00000003" "stream: FRAME_SIZE_ERROR";
  check "a reset that is too short" "030000000001" "0008" size;
  check "half a setting" "040000000000" "0003000000" size;
  check "settings acknowledged with settings" "040100000000" "000300000064" size;
  check "a ping that is too long" "060000000000" "616263646566676869" size;
  check "half a GOAWAY" "070000000000" "00000005" size;
  check "a window that is too short" "080000000001" "0001" size;
  check "a window that opens by nothing" "080000000001" "00000000" "stream: PROTOCOL_ERROR";
  check "that of the connection" "080000000000" "80000000" connection;
  check "push, perhaps" "040000000000" "000200000002" connection;
  check "a window that is too large" "040000000000" "000480000000" "connection: FLOW_CONTROL_ERROR";
  check "frames that are too small" "040000000000" "000500003fff" connection;
  check "frames that are too large" "040000000000" "000501000000" connection

let header () =
  let header = Frame.header (Cstruct.of_string (of_hex "1234560125ffffffff")) in
  Alcotest.(check int) "length" 0x123456 header.length;
  Alcotest.(check bool) "kind" true (header.kind = Some Headers);
  Alcotest.(check int) "flags" 0x25 header.flags;
  Alcotest.(check int) "a stream has 31 bits" Frame.max_number header.stream

(* What this side writes is what it would read. *)
let written_and_read () =
  let check name write expected =
    let bytes = written write in
    let header, frame = read bytes in
    let length = String.length bytes - Frame.header_size in
    Alcotest.(check int) (name ^ ": length") length header.length;
    Alcotest.(check string) name expected (Fmt.str "%d: %s" header.stream (result frame))
  in
  check "settings"
    (fun out ->
      Frame.settings out
        [
          Header_table_size 0; Enable_push false; Max_concurrent_streams 100;
          Initial_window_size 262_144; Max_frame_size 16_384; Max_header_list_size 65_536;
        ])
    "0: settings: table 0, push false, streams 100, window 262144, frame 16384, fields 65536";
  check "settings acknowledged" Frame.settings_acknowledged "0: settings acknowledged";
  check "ping" (fun out -> Frame.ping_answered out "abcdefgh") "0: ping answered";
  check "reset" (fun out -> Frame.reset out ~stream:3 Internal_error) "3: reset INTERNAL_ERROR";
  check "going away"
    (fun out -> Frame.going_away out ~last:Frame.max_number ~why:"" No_error)
    "0: going away after 2147483647: NO_ERROR";
  check "why"
    (fun out -> Frame.going_away out ~last:5 ~why:"half a setting" Frame_size_error)
    "0: going away after 5: FRAME_SIZE_ERROR";
  Alcotest.(check bool) "in words" true
    (String.ends_with ~suffix:"half a setting"
       (written (fun out -> Frame.going_away out ~last:5 ~why:"half a setting" Protocol_error)));
  let long =
    written (fun out -> Frame.going_away out ~last:5 ~why:(String.make 70_000 'x') No_error)
  in
  Alcotest.(check int) "a length of more than two bytes" (String.length long - Frame.header_size)
    (Frame.header (Cstruct.of_string long)).length;
  check "window" (fun out -> Frame.window out ~stream:5 1000) "5: window 1000";
  check "fields"
    (fun out -> Frame.fields out ~stream:7 ~ends_stream:false "abc")
    {|7: fields "abc"|};
  check "the last fields"
    (fun out -> Frame.fields out ~stream:7 ~ends_stream:true "abc")
    {|7: fields "abc", the end|};
  let data = Cstruct.create (Frame.header_size + 3) in
  Cstruct.blit_from_string "abc" 0 data Frame.header_size 3;
  Frame.set_data_header data ~stream:0x1234567 ~ends_stream:true 3;
  Alcotest.(check string) "data" {|data "abc", the end|}
    (result (snd (read (Cstruct.to_string data))));
  Alcotest.(check string) "its header" "000003000101234567"
    (to_hex (Cstruct.to_string ~len:Frame.header_size data))

(* A block that does not fit into one frame. *)
let long_blocks () =
  let parts size =
    let block = String.init size (fun i -> Char.chr (i land 0xff)) in
    let bytes = written (fun out -> Frame.fields out ~stream:1 ~ends_stream:true block) in
    let rec all from =
      if from = String.length bytes then []
      else
        let rest = Cstruct.of_string ~off:from bytes in
        let header = Frame.header rest in
        let payload = Cstruct.sub rest Frame.header_size header.length in
        (header, Frame.parse header payload) :: all (from + Frame.header_size + header.length)
    in
    let frames = all 0 in
    let text =
      String.concat ""
        (List.map
           (function
             | _, Ok (Frame.Fields { block; _ } | More_fields { block; _ }) ->
               Cstruct.to_string block
             | _, (Ok _ | Error _) -> Alcotest.fail "not a part of a block")
           frames)
    in
    Alcotest.(check bool) (Fmt.str "%d bytes are the same" size) true (String.equal block text);
    List.map
      (function
        | { Frame.length; _ }, Ok (Frame.Fields { ends_block; ends_stream; _ }) ->
          Fmt.str "fields %d%s%s" length
            (if ends_block then " end" else "")
            (if ends_stream then " last" else "")
        | { Frame.length; _ }, Ok (More_fields { ends_block; _ }) ->
          Fmt.str "more %d%s" length (if ends_block then " end" else "")
        | _, (Ok _ | Error _) -> "?")
      frames
  in
  let check size expected =
    Alcotest.(check (list string)) (string_of_int size) expected (parts size)
  in
  check 0 [ "fields 0 end last" ];
  check 16_384 [ "fields 16384 end last" ];
  check 16_385 [ "fields 16384 last"; "more 1 end" ];
  check 40_000 [ "fields 16384 last"; "more 16384"; "more 7232 end" ]

let anything =
  let open QCheck2.Gen in
  let frame =
    map3
      (fun kind rest payload ->
        let length = String.length payload in
        Fmt.str "\000%c%c%c%s%s" (Char.chr (length lsr 8)) (Char.chr (length land 0xff))
          (Char.chr kind) rest payload)
      (int_bound 12)
      (string_size ~gen:char (return 5))
      (string_size ~gen:char (oneof [ int_bound 20; int_bound 300 ]))
  in
  QCheck2.Test.make ~name:"any frame has a result" ~count:10_000 ~print:to_hex frame (fun bytes ->
    match snd (read bytes) with
    | Ok (Data_of { data; _ }) -> Cstruct.length data <= String.length bytes
    | Ok (Fields { block; _ } | More_fields { block; _ }) ->
      Cstruct.length block <= String.length bytes
    | Ok _ | Error _ -> true)

let tests =
  [
    Alcotest.test_case "the header" `Quick header;
    Alcotest.test_case "frames" `Quick frames;
    Alcotest.test_case "errors" `Quick errors;
    Alcotest.test_case "written and read" `Quick written_and_read;
    Alcotest.test_case "long blocks" `Quick long_blocks;
    QCheck_alcotest.to_alcotest anything;
  ]
