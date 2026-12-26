type code =
  | No_error
  | Protocol_error
  | Internal_error
  | Flow_control_error
  | Settings_timeout
  | Stream_closed
  | Frame_size_error
  | Refused_stream
  | Cancel
  | Compression_error
  | Connect_error
  | Enhance_your_calm
  | Inadequate_security
  | Http_1_1_required
  | Other of int

let code_and_name = function
  | No_error -> 0x0, "NO_ERROR"
  | Protocol_error -> 0x1, "PROTOCOL_ERROR"
  | Internal_error -> 0x2, "INTERNAL_ERROR"
  | Flow_control_error -> 0x3, "FLOW_CONTROL_ERROR"
  | Settings_timeout -> 0x4, "SETTINGS_TIMEOUT"
  | Stream_closed -> 0x5, "STREAM_CLOSED"
  | Frame_size_error -> 0x6, "FRAME_SIZE_ERROR"
  | Refused_stream -> 0x7, "REFUSED_STREAM"
  | Cancel -> 0x8, "CANCEL"
  | Compression_error -> 0x9, "COMPRESSION_ERROR"
  | Connect_error -> 0xa, "CONNECT_ERROR"
  | Enhance_your_calm -> 0xb, "ENHANCE_YOUR_CALM"
  | Inadequate_security -> 0xc, "INADEQUATE_SECURITY"
  | Http_1_1_required -> 0xd, "HTTP_1_1_REQUIRED"
  | Other n -> n, Printf.sprintf "error %d" n

let known_codes =
  [
    No_error; Protocol_error; Internal_error; Flow_control_error; Settings_timeout;
    Stream_closed; Frame_size_error; Refused_stream; Cancel; Compression_error; Connect_error;
    Enhance_your_calm; Inadequate_security; Http_1_1_required;
  ]

let int_of_code code = fst (code_and_name code)

let code_of_int n =
  Option.value (List.find_opt (fun code -> int_of_code code = n) known_codes) ~default:(Other n)

let pp_code ppf code = Format.pp_print_string ppf (snd (code_and_name code))

type kind =
  | Data
  | Headers
  | Priority
  | Rst_stream
  | Settings
  | Push_promise
  | Ping
  | Goaway
  | Window_update
  | Continuation

let int_of_kind = function
  | Data -> 0x0
  | Headers -> 0x1
  | Priority -> 0x2
  | Rst_stream -> 0x3
  | Settings -> 0x4
  | Push_promise -> 0x5
  | Ping -> 0x6
  | Goaway -> 0x7
  | Window_update -> 0x8
  | Continuation -> 0x9

let kinds =
  [ Data; Headers; Priority; Rst_stream; Settings; Push_promise; Ping; Goaway; Window_update;
    Continuation ]

(* Flags. A bit has another meaning in another kind of frame. *)
let ends_stream = 0x1
let acknowledges = 0x1
let ends_block = 0x4
let padded = 0x8
let with_priority = 0x20

type header = {
  length : int;
  kind : kind option;
  flags : int;
  stream : int;
}

let header_size = 9
let max_size = 16_384

(* The first bit of such a number is reserved: it is ignored, and sent as 0. *)
let max_number = 0x7fff_ffff
let default_window = 0xffff
let uint32 bytes at = Int32.to_int (Cstruct.BE.get_uint32 bytes at) land 0xffff_ffff
let number bytes at = uint32 bytes at land max_number

let header bytes =
  let kind = Cstruct.get_uint8 bytes 3 in
  {
    length = (Cstruct.BE.get_uint16 bytes 0 lsl 8) lor Cstruct.get_uint8 bytes 2;
    kind = List.find_opt (fun known -> int_of_kind known = kind) kinds;
    flags = Cstruct.get_uint8 bytes 4;
    stream = number bytes 5;
  }

let has header flag = header.flags land flag <> 0

type setting =
  | Header_table_size of int
  | Enable_push of bool
  | Max_concurrent_streams of int
  | Initial_window_size of int
  | Max_frame_size of int
  | Max_header_list_size of int

type t =
  | Data_of of { data : Cstruct.t; ends_stream : bool }
  | Fields of { block : Cstruct.t; ends_stream : bool; ends_block : bool }
  | More_fields of { block : Cstruct.t; ends_block : bool }
  | Reset of code
  | Settings_of of setting list
  | Settings_acknowledged
  | Ping_with of string
  | Ping_answered
  | Going_away of { last : int; code : code }
  | Window of int
  | Nothing

type error = {
  whole_connection : bool;
  code : code;
  why : string;
}

(* Reading *)

let ( let* ) = Result.bind
let error code why = Error { whole_connection = true; code; why }

let check condition code why = if condition then Ok () else error code why

let on_a_stream header =
  check (header.stream <> 0) Protocol_error "a frame for a stream has none"

let on_the_connection header =
  check (header.stream = 0) Protocol_error "a frame for the connection has a stream"

let has_length header length =
  check (header.length = length) Frame_size_error "a frame has not the length of its kind"

(* The payload without what only hides its length (§6.1). *)
let without_padding header payload =
  if not (has header padded) then Ok payload
  else
    let* () = check (header.length > 0) Frame_size_error "the length of the padding is missing" in
    let padding = Cstruct.get_uint8 payload 0 in
    let* () = check (padding < header.length) Protocol_error "more padding than bytes" in
    Ok (Cstruct.sub payload 1 (header.length - 1 - padding))

(* RFC 9113 has given up the priorities of RFC 7540. Their place is still there. *)
let priority_size = 5

let without_priority header payload =
  if not (has header with_priority) then Ok payload
  else
    let* () =
      check (Cstruct.length payload >= priority_size) Frame_size_error "half a priority"
    in
    Ok (Cstruct.shift payload priority_size)

let setting_size = 6

(* Without the text for a log that may follow. *)
let goaway_size = 8

let setting payload i =
  let at = i * setting_size in
  let value = uint32 payload (at + 2) in
  match Cstruct.BE.get_uint16 payload at with
  | 0x1 -> Ok (Some (Header_table_size value))
  | 0x2 ->
    let* () = check (value <= 1) Protocol_error "SETTINGS_ENABLE_PUSH is neither 0 nor 1" in
    Ok (Some (Enable_push (value = 1)))
  | 0x3 -> Ok (Some (Max_concurrent_streams value))
  | 0x4 ->
    let* () = check (value <= max_number) Flow_control_error "a window that is too large" in
    Ok (Some (Initial_window_size value))
  | 0x5 ->
    let largest = (1 lsl 24) - 1 in
    let* () =
      check (max_size <= value && value <= largest) Protocol_error
        "SETTINGS_MAX_FRAME_SIZE is out of its bounds"
    in
    Ok (Some (Max_frame_size value))
  | 0x6 -> Ok (Some (Max_header_list_size value))
  | _ -> Ok None

let settings_of payload =
  let count = Cstruct.length payload / setting_size in
  let rec all i settings =
    if i = count then Ok (Settings_of (List.rev settings))
    else
      let* setting = setting payload i in
      all (i + 1) (Option.to_list setting @ settings)
  in
  all 0 []

let parse header payload =
  match header.kind with
  | None -> Ok Nothing
  | Some Data ->
    let* () = on_a_stream header in
    let* data = without_padding header payload in
    Ok (Data_of { data; ends_stream = has header ends_stream })
  | Some Headers ->
    let* () = on_a_stream header in
    let* rest = without_padding header payload in
    let* block = without_priority header rest in
    Ok
      (Fields { block; ends_stream = has header ends_stream; ends_block = has header ends_block })
  | Some Continuation ->
    let* () = on_a_stream header in
    Ok (More_fields { block = payload; ends_block = has header ends_block })
  | Some Priority ->
    let* () = on_a_stream header in
    if header.length = priority_size then Ok Nothing
    else
      Error
        { whole_connection = false; code = Frame_size_error; why = "a priority has 5 bytes" }
  | Some Rst_stream ->
    let* () = on_a_stream header in
    let* () = has_length header 4 in
    Ok (Reset (code_of_int (uint32 payload 0)))
  | Some Settings ->
    let* () = on_the_connection header in
    if has header acknowledges then
      let* () = has_length header 0 in
      Ok Settings_acknowledged
    else
      let* () =
        check (header.length mod setting_size = 0) Frame_size_error "half a setting"
      in
      settings_of payload
  | Some Push_promise -> error Protocol_error "a response that nobody has asked for"
  | Some Ping ->
    let* () = on_the_connection header in
    let* () = has_length header 8 in
    Ok (if has header acknowledges then Ping_answered else Ping_with (Cstruct.to_string payload))
  | Some Goaway ->
    let* () = on_the_connection header in
    let* () = check (header.length >= goaway_size) Frame_size_error "half a GOAWAY" in
    Ok (Going_away { last = number payload 0; code = code_of_int (uint32 payload 4) })
  | Some Window_update ->
    let* () = has_length header 4 in
    let more = number payload 0 in
    if more > 0 then Ok (Window more)
    else
      Error
        {
          whole_connection = header.stream = 0;
          code = Protocol_error;
          why = "a window that opens by nothing";
        }

(* Writing *)

let add_header out kind ~flags ~stream length =
  Buffer.add_uint8 out (length lsr 16);
  Buffer.add_uint16_be out (length land 0xffff);
  Buffer.add_uint8 out (int_of_kind kind);
  Buffer.add_uint8 out flags;
  Buffer.add_int32_be out (Int32.of_int stream)

let add_uint32 out n = Buffer.add_int32_be out (Int32.of_int n)

let settings out settings =
  add_header out Settings ~flags:0 ~stream:0 (setting_size * List.length settings);
  List.iter
    (fun setting ->
      let id, value =
        match setting with
        | Header_table_size n -> 0x1, n
        | Enable_push allowed -> 0x2, Bool.to_int allowed
        | Max_concurrent_streams n -> 0x3, n
        | Initial_window_size n -> 0x4, n
        | Max_frame_size n -> 0x5, n
        | Max_header_list_size n -> 0x6, n
      in
      Buffer.add_uint16_be out id;
      add_uint32 out value)
    settings

let settings_acknowledged out = add_header out Settings ~flags:acknowledges ~stream:0 0

let ping_answered out data =
  add_header out Ping ~flags:acknowledges ~stream:0 (String.length data);
  Buffer.add_string out data

let reset out ~stream code =
  add_header out Rst_stream ~flags:0 ~stream 4;
  add_uint32 out (int_of_code code)

let going_away out ~last ~why code =
  add_header out Goaway ~flags:0 ~stream:0 (goaway_size + String.length why);
  add_uint32 out last;
  add_uint32 out (int_of_code code);
  Buffer.add_string out why

let window out ~stream n =
  add_header out Window_update ~flags:0 ~stream 4;
  add_uint32 out n

let fields out ~stream ~ends_stream:is_last block =
  let rec add kind ~flags from =
    let length = min max_size (String.length block - from) in
    let next = from + length in
    let ends = next = String.length block in
    add_header out kind ~stream length ~flags:(if ends then flags lor ends_block else flags);
    Buffer.add_substring out block from length;
    if not ends then add Continuation ~flags:0 next
  in
  add Headers ~flags:(if is_last then ends_stream else 0) 0

let end_of_data ~stream out = add_header out Data ~flags:ends_stream ~stream 0

let set_data_header bytes ~stream ~ends_stream:is_last length =
  Cstruct.BE.set_uint16 bytes 0 (length lsr 8);
  Cstruct.set_uint8 bytes 2 (length land 0xff);
  Cstruct.set_uint8 bytes 3 (int_of_kind Data);
  Cstruct.set_uint8 bytes 4 (if is_last then ends_stream else 0);
  Cstruct.BE.set_uint32 bytes 5 (Int32.of_int stream)
