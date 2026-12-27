(** What comes out of a field: the types of a schema, with the functions that give their
    values. *)

type 'ctx info = {
  ctx : 'ctx;
  wants : string list -> bool;
}

type (_, _) typ =
  | Scalar : {
      name : string;
      doc : string option;
      write : 'a -> (Yojson.Safe.t, string) result;
          (** An [Error] is for the log: the server is wrong, not the client. *)
    }
      -> ('ctx, 'a option) typ
  | Enum : {
      name : string;
      doc : string option;
      values : 'a Input.enum_value list;
    }
      -> ('ctx, 'a option) typ
  | Object : ('ctx, 'src) obj -> ('ctx, 'src option) typ
  | Abstract : ('ctx, 'a) abstract -> ('ctx, ('ctx, 'a) abstract_value option) typ
  | List : ('ctx, 'a) typ -> ('ctx, 'a list option) typ
  | Non_null : ('ctx, 'a option) typ -> ('ctx, 'a) typ

and ('ctx, 'src) obj = {
  name : string;
  doc : string option;
  id : 'src Type.Id.t;  (** Which of several objects with one name it is. *)
  fields : ('ctx, 'src) field list Lazy.t;
}

and ('ctx, 'src) field =
  | Field : {
      name : string;
      doc : string option;
      deprecated : string option;
      typ : ('ctx, 'a) typ;
      args : ('r, 'f) Input.arg_list;
      resolve : 'ctx info -> 'src -> 'f;
      result : 'r -> ('a, Error.t) result;
    }
      -> ('ctx, 'src) field

(** A union or an interface. ['a] tells its values from those of another one. *)
and ('ctx, 'a) abstract = {
  name : string;
  doc : string option;
  id : 'a Type.Id.t;
  kind : kind;
  mutable members : 'ctx member list;
  mutable is_complete : bool;  (** It is in a schema, so it gets no more members. *)
}

and kind =
  | Union
  | Interface of abstract_field list Lazy.t

and 'ctx member = Member : ('ctx, 'src) obj -> 'ctx member

and abstract_field =
  | Abstract_field : {
      name : string;
      doc : string option;
      deprecated : string option;
      typ : ('ctx, 'a) typ;
      args : ('a, 'f) Input.arg_list;
    }
      -> abstract_field

and ('ctx, 'a) abstract_value =
  | Abstract_value : ('ctx, 'src) obj * 'src -> ('ctx, 'a) abstract_value

type ('ctx, 'a) abstract_typ = ('ctx, ('ctx, 'a) abstract_value option) typ

type 'ctx subscription_field =
  | Subscription_field : {
      name : string;
      doc : string option;
      deprecated : string option;
      typ : ('ctx, 'a) typ;
      args : (('a -> unit) -> (unit, Error.t) result, 'f) Input.arg_list;
      resolve : 'ctx info -> 'f;
    }
      -> 'ctx subscription_field

(** {1 Making them}

    See {!Kirin_graphql}. *)

val string : ('ctx, string option) typ
val int : ('ctx, int option) typ
val float : ('ctx, float option) typ
val bool : ('ctx, bool option) typ
val id : ('ctx, string option) typ

val scalar :
  ?doc:string -> string -> coerce:('a -> Yojson.Safe.t) -> ('ctx, 'a option) typ

val enum : ?doc:string -> string -> values:'a Input.enum_value list -> ('ctx, 'a option) typ
val list : ('ctx, 'a) typ -> ('ctx, 'a list option) typ
val non_null : ('ctx, 'a option) typ -> ('ctx, 'a) typ

val field :
  ?doc:string ->
  ?deprecated:string ->
  string ->
  typ:('ctx, 'a) typ ->
  args:('a, 'f) Input.arg_list ->
  resolve:('ctx info -> 'src -> 'f) ->
  ('ctx, 'src) field

val io_field :
  ?doc:string ->
  ?deprecated:string ->
  string ->
  typ:('ctx, 'a) typ ->
  args:(('a, Error.t) result, 'f) Input.arg_list ->
  resolve:('ctx info -> 'src -> 'f) ->
  ('ctx, 'src) field

val obj : ?doc:string -> string -> fields:('ctx, 'src) field list -> ('ctx, 'src option) typ
val union : ?doc:string -> string -> ('ctx, 'a) abstract_typ

val abstract_field :
  ?doc:string ->
  ?deprecated:string ->
  string ->
  typ:('ctx, 'a) typ ->
  args:('a, 'f) Input.arg_list ->
  abstract_field

val interface :
  ?doc:string ->
  string ->
  fields:(('ctx, 'a) abstract_typ -> abstract_field list) ->
  ('ctx, 'a) abstract_typ

val add_type :
  ('ctx, 'a) abstract_typ -> ('ctx, 'src option) typ -> 'src -> ('ctx, 'a) abstract_value

type 'a fixpoint = {
  obj :
    'ctx 'src.
    ?doc:string -> string -> fields:('a -> ('ctx, 'src) field list) -> ('ctx, 'src option) typ;
  interface :
    'ctx 'b.
    ?doc:string -> string -> fields:('a -> abstract_field list) -> ('ctx, 'b) abstract_typ;
}

val fix : ('a fixpoint -> 'a) -> 'a

val subscription_field :
  ?doc:string ->
  ?deprecated:string ->
  string ->
  typ:('ctx, 'a) typ ->
  args:(('a -> unit) -> (unit, Error.t) result, 'f) Input.arg_list ->
  resolve:('ctx info -> 'f) ->
  'ctx subscription_field

(** {1 Looking at them} *)

(** Whether null can be a value of it. *)
val is_nullable : ('ctx, 'a) typ -> bool

(** The object that is the root of the queries or the mutations. *)
val root : string -> ('ctx, unit) field list -> ('ctx, unit) obj
