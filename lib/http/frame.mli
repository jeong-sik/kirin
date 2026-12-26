(** The frames of HTTP/2 (RFC 9113 §4, §6): bytes to values, and back.

    What is checked here needs nothing but the frame itself. Whether it may come now
    is a question for the connection. *)

(** Why a stream or a connection ends (§7). *)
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

val pp_code : Format.formatter -> code -> unit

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

(** What every frame begins with. *)
type header = {
  length : int;  (** of the payload, which follows *)
  kind : kind option;  (** [None] is one that this side does not know. *)
  flags : int;
  stream : int;  (** 0 is the connection. *)
}

(** 9 bytes. *)
val header_size : int

(** [header bytes] reads the first {!header_size} bytes. *)
val header : Cstruct.t -> header

(** The largest payload that both sides may send without a setting, 16,384 bytes. This
    side does not allow more. *)
val max_size : int

(** A window or a number of streams is at most this, 2{^31}-1. *)
val max_number : int

(** The window that both sides have without a setting, 65,535 bytes: each stream has one,
    and the connection another. *)
val default_window : int

type setting =
  | Header_table_size of int
  | Enable_push of bool
  | Max_concurrent_streams of int
  | Initial_window_size of int
  | Max_frame_size of int
  | Max_header_list_size of int

(** The bytes in a frame are a part of the payload that it was read from. *)
type t =
  | Data_of of { data : Cstruct.t; ends_stream : bool }
  | Fields of { block : Cstruct.t; ends_stream : bool; ends_block : bool }
      (** HEADERS: the beginning of a block of header fields. *)
  | More_fields of { block : Cstruct.t; ends_block : bool }  (** CONTINUATION *)
  | Reset of code
  | Settings_of of setting list  (** Without those that this side does not know. *)
  | Settings_acknowledged
  | Ping_with of string
  | Ping_answered
  | Going_away of { last : int; code : code }
  | Window of int  (** So much more may be sent. *)
  | Nothing  (** A frame without a meaning here, which has to be ignored. *)

type error = {
  whole_connection : bool;  (** or only the stream of the frame *)
  code : code;
  why : string;
}

(** [parse header payload] is the frame with that header.

    A server never gets PUSH_PROMISE, and a client neither when it has said so. So
    that is an error here. *)
val parse : header -> Cstruct.t -> (t, error) result

(** {1 Writing}

    Each of these adds one frame to a buffer. *)

val settings : Buffer.t -> setting list -> unit
val settings_acknowledged : Buffer.t -> unit
val ping_answered : Buffer.t -> string -> unit
val reset : Buffer.t -> stream:int -> code -> unit

(** [going_away out ~last ~why code] says that the connection ends, and that no stream after
    [last] was looked at. [why] is for whoever looks for the defect of a client. *)
val going_away : Buffer.t -> last:int -> why:string -> code -> unit

(** [window out ~stream n] allows the other side [n] bytes more, for a stream or, with
    0, for the connection. *)
val window : Buffer.t -> stream:int -> int -> unit

(** [fields out ~stream ~ends_stream block] sends a block of header fields, in more than
    one frame if it is long. *)
val fields : Buffer.t -> stream:int -> ends_stream:bool -> string -> unit

(** [end_of_data out ~stream] is a DATA frame without data, the last one of [stream]. *)
val end_of_data : stream:int -> Buffer.t -> unit

(** [set_data_header bytes ~stream ~ends_stream length] writes the header of a DATA
    frame to the first {!header_size} of [bytes]. *)
val set_data_header : Cstruct.t -> stream:int -> ends_stream:bool -> int -> unit
