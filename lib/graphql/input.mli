(** What goes into a field: the types of arguments, and how their values are read. *)

(** A value without variables. *)
type value = Graphql_parser.const_value

type 'a enum_value = {
  name : string;
  doc : string option;
  deprecated : string option;
  value : 'a;
}

type _ typ =
  | Scalar : {
      name : string;
      doc : string option;
      coerce : value -> ('a, string) result;
    }
      -> 'a option typ
  | Enum : { name : string; doc : string option; values : 'a enum_value list } -> 'a option typ
  | Object : {
      name : string;
      doc : string option;
      id : 'a Type.Id.t;
      fields : ('a, 'f) arg_list Lazy.t;
      coerce : 'f;
    }
      -> 'a option typ
  | List : 'a typ -> 'a list option typ
  | Non_null : 'a option typ -> 'a typ

(** With a [default] the type is never null. *)
and 'a arg = {
  name : string;
  doc : string option;
  typ : 'a typ;
  default : value option;
}

and (_, _) arg_list =
  | [] : ('r, 'r) arg_list
  | ( :: ) : 'a arg * ('r, 'f) arg_list -> ('r, 'a -> 'f) arg_list

(** {1 Making them}

    See {!Kirin_graphql.Arg}. *)

val enum_value : ?doc:string -> ?deprecated:string -> string -> value:'a -> 'a enum_value
val string : string option typ
val int : int option typ
val float : float option typ
val bool : bool option typ
val id : string option typ
val scalar : ?doc:string -> string -> coerce:(value -> ('a, string) result) -> 'a option typ
val enum : ?doc:string -> string -> values:'a enum_value list -> 'a option typ
val obj : ?doc:string -> string -> fields:('a, 'f) arg_list -> coerce:'f -> 'a option typ
val list : 'a typ -> 'a list option typ
val non_null : 'a option typ -> 'a typ
val arg : ?doc:string -> string -> typ:'a typ -> 'a arg
val arg' : ?doc:string -> string -> typ:'a option typ -> default:value -> 'a arg

type 'a fixpoint = {
  obj :
    'b 'f. ?doc:string -> string -> fields:('a -> ('b, 'f) arg_list) -> coerce:'f -> 'b option typ;
}

val fix : ('a fixpoint -> 'a) -> 'a

(** {1 Reading values} *)

(** Where in an argument something is wrong, the innermost step first, and what. *)
type problem = { at : step list; what : string }

and step = Field of string | Item of int

(** [place "$filter" at] is ["$filter.tags[1]"]. *)
val place : string -> step list -> string

(** [read typ value] calls the functions of the application, so it raises what they raise. *)
val read : 'a typ -> value -> ('a, problem) result

(** [read_all args given] is [Ok apply], where [apply f] is [f] with the values of all
    arguments. It does not look for names in [given] that are not in [args]. *)
val read_all : ('r, 'f) arg_list -> (string * value) list -> ('f -> 'r, problem) result

(** [of_json typ json] is the value of a variable. JSON has only texts where a document has
    the name of an enum value, and it may write an integer as [1.0]. What does not fit [typ]
    stays as it is, for {!read} to refuse. *)
val of_json : 'a typ -> Yojson.Safe.t -> value

(** {1 For the schema} *)

(** The value as a document has it, such as [{x: 1, color: RED}]. *)
val to_string : value -> string

(** Whether an [Int] can have this value: it has 32 bits. *)
val is_int32 : int -> bool
