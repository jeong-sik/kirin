type error = Error.t

let error = Error.make

(* -- Types --------------------------------------------------------------------------------- *)

type ('ctx, 'a) typ = ('ctx, 'a) Output.typ
type 'a enum_value = 'a Input.enum_value

let string = Output.string
let int = Output.int
let float = Output.float
let bool = Output.bool
let id = Output.id
let non_null = Output.non_null
let list = Output.list
let scalar = Output.scalar
let enum_value = Input.enum_value
let enum = Output.enum

module Arg = struct
  type value = Input.value
  type 'a arg_typ = 'a Input.typ
  type 'a arg = 'a Input.arg

  type ('r, 'f) arg_list = ('r, 'f) Input.arg_list =
    | [] : ('r, 'r) arg_list
    | ( :: ) : 'a arg * ('r, 'f) arg_list -> ('r, 'a -> 'f) arg_list

  type 'a fixpoint = 'a Input.fixpoint = {
    obj :
      'b 'f.
      ?doc:string -> string -> fields:('a -> ('b, 'f) arg_list) -> coerce:'f -> 'b option arg_typ;
  }

  let arg = Input.arg
  let arg' = Input.arg'
  let string = Input.string
  let int = Input.int
  let float = Input.float
  let bool = Input.bool
  let id = Input.id
  let non_null = Input.non_null
  let list = Input.list
  let scalar = Input.scalar
  let enum = Input.enum
  let obj = Input.obj
  let fix = Input.fix
end

(* -- Objects ------------------------------------------------------------------------------- *)

type 'ctx info = 'ctx Output.info = {
  ctx : 'ctx;
  wants : string list -> bool;
}

type ('ctx, 'src) field = ('ctx, 'src) Output.field

let field = Output.field
let io_field = Output.io_field
let obj = Output.obj

type ('ctx, 'a) abstract_value = ('ctx, 'a) Output.abstract_value
type ('ctx, 'a) abstract_typ = ('ctx, ('ctx, 'a) abstract_value option) typ
type abstract_field = Output.abstract_field

let union = Output.union
let abstract_field = Output.abstract_field
let interface = Output.interface
let add_type = Output.add_type

type 'a fixpoint = 'a Output.fixpoint = {
  obj :
    'ctx 'src.
    ?doc:string -> string -> fields:('a -> ('ctx, 'src) field list) -> ('ctx, 'src option) typ;
  interface :
    'ctx 'b.
    ?doc:string -> string -> fields:('a -> abstract_field list) -> ('ctx, 'b) abstract_typ;
}

let fix = Output.fix

(* -- Operations ---------------------------------------------------------------------------- *)

type 'ctx subscription_field = 'ctx Output.subscription_field

let subscription_field = Output.subscription_field

type 'ctx schema = 'ctx Schema.t

let schema = Schema.make

type limits = Limits.t = {
  bytes : int;
  fields : int;
  nesting : int;
  batch : int;
}

let default_limits = Limits.default
let handler = Endpoint.handler

let routes ?limits ?introspection ~context path schema =
  let handler = handler ?limits ?introspection ~context schema in
  [ Kirin.get path handler; Kirin.post path handler ]

let execute ?(limits = Limits.default) ?(variables = []) ?operation_name ~ctx schema document =
  Operation.answer schema limits ~introspection:true
    ~context:(fun () -> ctx)
    { document; operation_name; variables }

module Relay = Relay
