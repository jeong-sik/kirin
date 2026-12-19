(** Simple HTML Template Engine (Mustache-like syntax)

    Supports variable interpolation, conditionals, iteration,
    partials, and HTML escaping.

    @since 1.0.0
    @status stable *)

(** {1 Types} *)

(** Template context (Yojson for flexibility) *)
type context = Yojson.Safe.t

(** Template AST node *)
type node =
    Text of string
  | Var of string * bool
  | If of string * node list * node list option
  | Unless of string * node list
  | Each of string * node list
  | Partial of string
  | Comment

(** Partial resolver function *)
type partials = string -> string option

(** {1 Context Builders} *)

val empty_context : [> `Assoc of 'a list ]
val context : ('a * 'b) list -> [> `Assoc of ('a * [> `String of 'b ]) list ]
val context_of : 'a -> [> `Assoc of 'a ]

(** {1 Context Operations} *)

val lookup : ([> `Assoc of (string * 'a) list ] as 'a) -> string -> 'a option
val value_to_string :
  [< `Assoc of 'a
   | `Bool of bool
   | `Float of float
   | `Int of int
   | `List of 'b
   | `Null
   | `String of string ] ->
  string
val is_truthy :
  [> `Bool of bool
   | `Int of int
   | `List of 'a list
   | `Null
   | `String of string ] ->
  bool

(** {1 HTML} *)

val html_escape : string -> string

(** {1 Parsing} *)

val parse : string -> node list

(** {1 Rendering} *)

(** Total partial expansions allowed in one render call (100_000). *)
val max_partial_expansions : int

(** Partial includes ([{{> name}}]) are limited per render call:
    they nest at most 32 deep and expand at most
    {!max_partial_expansions} times in total.
    A cyclic [partials] resolver therefore ends instead of exhausting
    the stack or running for hours. An include past either limit
    renders as the empty string, the rest of the template still
    renders, and one [Logger.warn] line is written per limit per call.
    The limits apply to [render], [render_nodes], [render_node] and
    [html]. *)

val no_partials : 'a -> 'b option

val render :
  ?partials:(string -> string option) ->
  ([< `Assoc of (string * 'a) list
    | `Bool of bool
    | `Float of float
    | `Int of int
    | `List of 'a list
    | `Null
    | `String of string
    > `Assoc `Bool `Int `List `Null `String ]
   as 'a) ->
  string -> string

val render_nodes :
  ?partials:(string -> string option) ->
  ([< `Assoc of (string * 'a) list
    | `Bool of bool
    | `Float of float
    | `Int of int
    | `List of 'a list
    | `Null
    | `String of string
    > `Assoc `Bool `Int `List `Null `String ]
   as 'a) ->
  node list -> string

val render_node :
  ?partials:(string -> string option) ->
  ([< `Assoc of (string * 'a) list
    | `Bool of bool
    | `Float of float
    | `Int of int
    | `List of 'a list
    | `Null
    | `String of string
    > `Assoc `Bool `Int `List `Null `String ]
   as 'a) ->
  node -> string

(** {1 Response Helpers} *)

val html :
  ?partials:(string -> string option) ->
  ([< `Assoc of (string * 'a) list
    | `Bool of bool
    | `Float of float
    | `Int of int
    | `List of 'a list
    | `Null
    | `String of string
    > `Assoc `Bool `Int `List `Null `String ]
   as 'a) ->
  string -> Response.t

(** {1 Utilities} *)

val from_string : 'a -> 'a
val interpolate : string -> (string * string) list -> string
