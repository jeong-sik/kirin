(** What can be wrong with a value. {!Schema.Error} says what each means. *)

type constant = [ `Bool of bool | `Int of int | `String of string ]
type number = [ `Float of float | `Int of int ]
type json_type = String | Integer | Number | Boolean | Array | Object

type code =
  | Required
  | Repeated_field
  | Unknown_field
  | Wrong_type of json_type
  | Not_a_file
  | Not_utf_8
  | Too_short of { min_length : int }
  | Too_long of { max_length : int }
  | Wrong_pattern of { pattern : string }
  | Wrong_format of Text_format.t
  | Too_small of { minimum : number; exclusive : bool }
  | Too_large of { maximum : number; exclusive : bool }
  | Not_multiple_of of number
  | Too_few_items of { min_items : int }
  | Too_many_items of { max_items : int }
  | Duplicate_item
  | Not_in_enum of string list
  | Not_constant of constant
  | No_match
  | Refused of string
  | Not_json of Json.error
  | More_errors of { omitted : int }

type t = { path : string list; code : code }

val message : t -> string
val to_json : t list -> Yojson.Safe.t

(** {1 Other errors in the same shape} *)

(** An error in an answer: [name] is for programs, and the text for people. *)
val entry : path:string list -> name:string -> string -> Yojson.Safe.t

(** The one shape of all answers about bad input. *)
val answer : Yojson.Safe.t list -> Yojson.Safe.t
