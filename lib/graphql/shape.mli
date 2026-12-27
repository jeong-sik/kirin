(** A schema as plain data: what a client can see of it. The checks of a document and the
    introspection look only at this. *)

module Names : Map.S with type key = string
module Name_set : Set.S with type elt = string

type typ = Graphql_parser.typ =
  | NamedType of string
  | ListType of typ
  | NonNullType of typ

(** An argument of a field, or a field of an input object. *)
type argument = {
  name : string;
  doc : string option;
  typ : typ;
  default : Input.value option;
  problem : Input.problem option;  (** Why the default does not fit the type. *)
}

type field = {
  name : string;
  doc : string option;
  deprecated : string option;
  typ : typ;
  args : argument list;
  read : (string * Input.value) list -> (unit, Input.problem) result;
      (** Reads the values of all arguments as for the resolver. It raises what the functions
          of the application raise. *)
}

type value = { name : string; doc : string option; deprecated : string option }

type kind =
  | Scalar
  | Enum of value list
  | Input of argument list
  | Object of { fields : field list; interfaces : string list }
  | Interface of { fields : field list; objects : string list }
  | Union of { objects : string list }

type named = { name : string; doc : string option; kind : kind }

(** A type that has fields, or objects with fields. *)
type composite = {
  name : string;
  is_object : bool;
  fields : field Names.t;  (** With [__typename], and for a query [__schema] and [__type]. *)
  objects : Name_set.t;  (** What a value of this type can be: for an object only that. *)
}

type t

(** [describe] goes through everything that a field leads to. Whatever was lazy in the types
    has been computed afterwards. So a schema can be used by several domains.
    @raise Invalid_argument if two types have the same name and are not the same. *)
val describe :
  query:('ctx, unit) Output.obj ->
  mutation:('ctx, unit) Output.obj option ->
  subscriptions:'ctx Output.subscription_field list option ->
  introspection:('ctx, unit) Output.field list ->
  t

(** {1 Looking things up} *)

(** The types of the application, in the order in which the fields lead to them. *)
val own : t -> named list

(** The same, and then those of the introspection. *)
val all : t -> named list

val find : t -> string -> named option
val composite : t -> string -> composite option
val query : t -> composite
val mutation : t -> composite option
val subscription : t -> composite option

(** The type of a variable. *)
type input =
  | Nullable : 'a option Input.typ -> input
  | Required : 'a Input.typ -> input

(** [None] when no argument has a type of this name. *)
val input : t -> typ -> input option

(** {1 Parts of it} *)

(** [__typename], which every object, interface and union has. *)
val typename : field

(** The name of the root of the subscriptions. *)
val subscription_name : string

(** What [describe] says about the arguments of a field. *)
val arguments_of : ('r, 'f) Input.arg_list -> argument list

(** ["[User!]"] *)
val typ_to_string : typ -> string

(** ["User"], what is inside of lists. *)
val name_of_typ : typ -> string
