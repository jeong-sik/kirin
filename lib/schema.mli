(** What a handler accepts, declared once.

    An ['a t] says which JSON values are accepted and what OCaml value each of
    them becomes. {!decode} reads with it, {!decode_pairs} reads the fields of a
    form or a query string, and {!json_schema} writes it down for clients.

    {[
      type user = { name : string; age : int option; tags : string list }

      let user =
        Schema.(
          let+ name = field "name" (string ~min_length:1 ~max_length:100 ())
          and+ age = optional_field "age" (int ~minimum:0 ())
          and+ tags = field ~default:[] "tags" (list (string ())) in
          { name; age; tags })

      let from_json json = Schema.decode (Schema.obj user) json
      let from_form pairs = Schema.decode_pairs user pairs
    ]}

    {!Input} reads whole requests this way.

    Declare a schema once, when the program starts: a wrong declaration, such as
    a broken pattern or a minimum above the maximum, raises [Invalid_argument]
    there. All domains may use it at the same time.

    @since 3.0.0
    @status stable *)

(** ['a t] describes a value that becomes an ['a]. *)
type 'a t

(** ['a fields] describes the members of an object, or the fields of a form,
    that together become an ['a]. *)
type 'a fields

(** {1 Simple values} *)

(** What a text can be asked to be. The whole text has to be of that kind.

    - [`Email]: what browsers accept in [<input type="email">], with at least
      one dot in the domain. Whether the address exists, only a mail to it
      tells.
    - [`Uuid]: in upper or lower case. The value that you get is in lower case.
    - [`Http_url]: an absolute [http] or [https] URL without spaces. A user name
      in it is refused, because [https://bank.example@other.example/] leads to
      [other.example].
    - [`Date]: a day that exists, such as [2024-02-29].
    - [`Date_time]: an instant as RFC 3339 writes it, with its offset:
      [2024-12-25T10:30:00Z] or [2024-12-25T10:30:00.5+09:00]. A leap second,
      [23:59:60] in UTC, is accepted. *)
type format = [ `Date | `Date_time | `Email | `Http_url | `Uuid ]

(** A text. It is always UTF-8, and its length is counted in Unicode scalar
    values, so that ["안녕"] has 2.

    [pattern] is a regular expression with the syntax of JavaScript's [u] flag.
    It is searched anywhere in the text, so anchor it with [^] and [$] to
    describe the whole text; [$] matches at the end of the text only. [\d],
    [[가-힣]], [{2,4}] and [(?:a|b)] work. Look-around, back-references, [\b]
    and [\p{ }] do not: they raise [Invalid_argument] here, as a broken pattern
    does.

    Give a [max_length] with a [pattern]: a longer text is not matched at all.
    Matching takes time in proportion to the length of the text and to the size
    of the pattern, in which [.{0,80}] counts as 80 characters, and no other
    fiber of the domain runs meanwhile. *)
val string :
  ?min_length:int -> ?max_length:int -> ?pattern:string -> ?format:format -> unit -> string t

(** A whole number that fits into an [int]. [3.0] is one, as in JSON Schema.
    [multiple_of] has to be above 0. *)
val int : ?minimum:int -> ?maximum:int -> ?multiple_of:int -> unit -> int t

(** A finite number. The exclusive limits are not accepted themselves.

    [multiple_of] works for decimal steps such as [0.01], which a [float] does
    not hold exactly: the value may be off by the rounding of the two numbers.
    An amount of money is better an {!int} that counts the smallest unit. *)
val float :
  ?minimum:float ->
  ?maximum:float ->
  ?exclusive_minimum:float ->
  ?exclusive_maximum:float ->
  ?multiple_of:float ->
  unit ->
  float t

val bool : bool t

(** One of the names, each with its value:
    [enum [ ("draft", Draft); ("published", Published) ]]. *)
val enum : (string * 'a) list -> 'a t

type constant = [ `Bool of bool | `Int of int | `String of string ]

(** Exactly this value. *)
val const : constant -> unit t

(** Any JSON value, as it is. *)
val json : Yojson.Safe.t t

(** A file of a form, as {!Multipart.read} returns it. Its name and its type are
    what the client says. JSON has no files, so {!decode} never accepts one. *)
val file : Multipart.file t

(** {1 Values with parts} *)

(** A list. Items are the same for [unique_items] when they are the same JSON
    value: [1] and [1.0] are, and so are two objects with their names in a
    different order. The text of an item in a form stands for the value that its
    schema reads: for an {!int}, [2] and [02] are the same. *)
val list : ?min_items:int -> ?max_items:int -> ?unique_items:bool -> 'a t -> 'a list t

(** [null] as [None]. A field that may be missing is another thing: see
    {!optional_field}. *)
val nullable : 'a t -> 'a option t

(** An object. Members that [fields] does not declare are ignored, or errors
    with [~additional:false]. A declared member that is there twice is an
    error. *)
val obj : ?additional:bool -> 'a fields -> 'a t

(** An object whose member [tag] says which case it is. That member comes with
    the case and is not declared in its fields.

    {[
      type shape = Circle of float | Square of float

      let shape =
        Schema.(
          tagged "type"
            [ ("circle", let+ radius = field "radius" (float ()) in Circle radius);
              ("square", let+ side = field "side" (float ()) in Square side) ])
    ]} *)
val tagged : string -> (string * 'a fields) list -> 'a t

(** What the first of the schemas that accepts the value makes of it. When none
    does, the error is {!Error.No_match} for the whole value, without the reasons
    of the branches. {!tagged} gives errors that name the field, so prefer it for
    objects that can say what they are. *)
val any_of : 'a t list -> 'a t

(** A check or a conversion of your own. [Error message] becomes the error
    {!Error.Refused} with that message, which goes to the client. JSON Schema cannot
    say what the function does, so {!json_schema} leaves it out. *)
val map : ('a -> ('b, string) result) -> 'a t -> 'b t

(** A schema that contains itself, inside a field or a list. The name is for
    {!json_schema}: letters, digits, [.], [_] and [-].

    {[
      type tree = { value : int; children : tree list }

      let tree =
        Schema.(
          recursive "Tree" (fun tree ->
              obj
                (let+ value = field "value" (int ())
                 and+ children = field ~default:[] "children" (list tree) in
                 { value; children })))
    ]} *)
val recursive : string -> ('a t -> 'a t) -> 'a t

(** [named name schema] is [schema], and accepts the same. The name is for documents, as in
    {!recursive}: {!json_schema} writes the schema once, and refers to it everywhere else.
    In a document of {!Api} it is what people read, and what the type is called in a client
    that a program makes. *)
val named : string -> 'a t -> 'a t

(** {1 Fields} *)

(** A field that has to be there, or that is [default] when it is missing. The
    default is not checked against the schema.

    [description] says what the field is for, to people and to language models:
    {!json_schema} has it, and errors do not. *)
val field : ?default:'a -> ?description:string -> string -> 'a t -> 'a fields

(** [None] when the field is missing. [null] is not the same as missing. To
    accept both write [optional_field name (nullable schema)]: then [None] is a
    field that was not sent, and [Some None] is one that was sent as [null], or
    in a form as the empty text. A page that changes a record needs the
    difference: the one stays as it is, the other is cleared. *)
val optional_field : ?description:string -> string -> 'a t -> 'a option fields

(** No field at all, for a case of {!tagged} that has none. *)
val return : 'a -> 'a fields

val ( let+ ) : 'a fields -> ('a -> 'b) -> 'b fields

(** Raises [Invalid_argument] when both sides declare the same name. *)
val ( and+ ) : 'a fields -> 'b fields -> ('a * 'b) fields

(** {1 Errors} *)

(** What is wrong with a value. *)
module Error : sig
  type number = [ `Float of float | `Int of int ]
  type json_type = String | Integer | Number | Boolean | Array | Object

  (** The text after each is its name in {!to_json}, for programs to compare
      with. *)
  type code =
    | Required  (** ["required_field"] *)
    | Repeated_field  (** ["repeated_field"]: the name is there more than once. *)
    | Unknown_field  (** ["unknown_field"], only with [obj ~additional:false]. *)
    | Wrong_type of json_type  (** ["type_error"] *)
    | Not_a_file  (** ["not_a_file"] *)
    | Not_utf_8  (** ["invalid_utf8"] *)
    | Too_short of { min_length : int }  (** ["string_too_short"] *)
    | Too_long of { max_length : int }  (** ["string_too_long"] *)
    | Wrong_pattern of { pattern : string }  (** ["pattern_mismatch"] *)
    | Wrong_format of format  (** ["format_invalid"] *)
    | Too_small of { minimum : number; exclusive : bool }  (** ["number_too_small"] *)
    | Too_large of { maximum : number; exclusive : bool }  (** ["number_too_large"] *)
    | Not_multiple_of of number  (** ["not_multiple_of"] *)
    | Too_few_items of { min_items : int }  (** ["array_too_short"] *)
    | Too_many_items of { max_items : int }  (** ["array_too_long"] *)
    | Duplicate_item  (** ["duplicate_item"] *)
    | Not_in_enum of string list  (** ["invalid_enum"] *)
    | Not_constant of constant  (** ["const_mismatch"] *)
    | No_match  (** ["any_of_none"] *)
    | Refused of string  (** ["custom_validation"], with the message of {!map}. *)
    | Not_json of Json.error
        (** ["parse_error"]: a field of a form has to be JSON text and is not. *)
    | More_errors of { omitted : int }
        (** ["more_errors"], always the last one: there are more errors than were
            asked for. *)

  (** [path] is the names of the fields and the positions in lists, counted from
      0, that lead to the value: [["items"; "3"; "price"]]. It is empty for the
      whole value. *)
  type t = { path : string list; code : code }

  (** The error in English, to be read after the name of the field:
      ["must be at least 3 characters"]. *)
  val message : t -> string

  (** The first of the errors as a sentence, for a reader who gets one line:
      ["items.3.price must be at least 0 (and more)"]. Empty for none. *)
  val summary : t list -> string

  (** [[{"path": "items.3.price", "message": ..., "code": ...}]]. The path of the
      whole value is ["root"]. *)
  val to_json : t list -> Yojson.Safe.t
end

(** {1 Reading} *)

(** 100 *)
val default_max_errors : int

(** [decode schema json] is the value that [schema] makes of [json], or all of
    its errors: the fields in the order of their declaration, the items in the
    order of the list. After [max_errors] (default {!default_max_errors}) the
    rest are only counted, in a last error {!Error.More_errors}. Without that, the
    answer to 2 MB of wrong items would be 67 MB of errors.

    The time is in proportion to the size of [json], also for unions inside
    recursive schemas. The stack grows with the depth of [json], which
    {!Json.parse} limits for text from outside. *)
val decode : ?max_errors:int -> 'a t -> Yojson.Safe.t -> ('a, Error.t list) result

(** [decode_pairs fields pairs] is the same for the pairs of a form or a query
    string, as {!Urlencoded.parse} returns them. [files] (default none) are the
    files of a form, as {!Multipart.read} returns them. Names that [fields] does
    not declare are ignored. The schema of a field says how its text is read:

    - {!string}, {!enum}: the text itself;
    - {!int}: decimal digits, after a [-] or not; {!float}: also with a fraction
      and an exponent;
    - {!bool}: [true], [1], [yes], [on], or [false], [0], [no], [off], in upper
      or lower case;
    - {!const}: as the text, the whole number or the boolean that it is;
    - {!list}: an item for each time that the name is there. Without the name
      the field is missing, so a list that may be empty needs a default. With
      any other schema a repeated name is an error;
    - {!nullable}: the empty text is [None];
    - {!file}: not at all, it has to be in [files];
    - {!map}, {!any_of}, {!recursive}: as the schemas inside them;
    - {!obj}, {!tagged}, {!json}, and a list inside a list: JSON text.

    A script gives a part of a form a type by sending a [Blob], and then it is in
    [files]. So a field that has no {!file} in its schema is read from there too:
    JSON whatever its type is, and every other value when the type is
    [text/plain].

    A browser sends an empty text for an input that nobody filled in. So the
    empty text counts as missing for an {!optional_field} and for a {!field}
    with a default, unless their schema has a [null].

    A browser sends each line break of a [<textarea>] as two characters, CR and
    LF, and both count for [max_length]. *)
val decode_pairs :
  ?max_errors:int ->
  ?files:(string * Multipart.file) list ->
  'a fields ->
  (string * string) list ->
  ('a, Error.t list) result

(** {1 Documentation} *)

(** The schema as JSON Schema 2020-12, which OpenAPI 3.1 uses. Everything that
    {!decode} accepts is valid for it, except that a validator which checks
    [format], a hint in that standard, may judge a few addresses differently.
    The other way round there are rules that it cannot say: those of {!map},
    that the whole numbers fit into an [int], that an [`Http_url] is [http] or
    [https]. A {!file} is written as OpenAPI 3.1 has it for raw bytes: with a
    [contentMediaType] and without a [type].

    A schema with a name, which is a {!recursive} or a {!named} one, is written once
    under ["$defs"], and used by references that start at the top of the value. Raises
    [Invalid_argument] when two schemas in it have the same name. *)
val json_schema : 'a t -> Yojson.Safe.t

(** {1 For {!Api}}

    No application needs these. *)

module Private : sig
  (** A schema whose values do not matter where it is used. *)
  type any = Any : 'a t -> any

  type field = {
    name : string;
    schema : any;
    is_required : bool;
    description : string option;
  }

  (** In the order of the declaration. *)
  val fields : 'a fields -> field list

  (** What {!decode_pairs} takes for a value. *)
  type single =
    | Plain of { has_type : bool }
        (** The text itself. JSON Schema says no [type] of a union, and then OpenAPI takes it
            for a file unless it is told that it is a text. *)
    | Json_text
    | Upload

  (** The [Content-Type] of a part that is {!Plain}. *)
  val plain_type : string

  (** One of them, or one for each item of a list. *)
  type carried = One of single | Each of single

  (** Why nothing can be said for all values of a schema. *)
  type obstacle =
    | Null  (** [null] is one of them. In a form, an empty text stands for it. *)
    | Mixed  (** Some are carried in one way, and some in another one. *)

  val carried : 'a t -> (carried, obstacle) result

  (** Whether a {!file} can be somewhere in a value. *)
  val has_file : 'a t -> bool

  (** Whether an empty text or an empty list is a value of the schema. *)
  val has_empty : 'a t -> bool

  (** The schemas with a name in one document. *)
  type definitions

  (** [definitions place] is empty. A reference to one of them is [place] and its name. *)
  val definitions : string -> definitions

  (** [used_by user definitions] is the same table, for the schemas of [user], such as a
      route. The error about two schemas with one name says where the two are. *)
  val used_by : string -> definitions -> definitions

  (** [describe definitions schema] is the keywords of [schema]. What has a name in it goes
      into [definitions].
      @raise Invalid_argument if another schema is there under the same name. *)
  val describe : definitions -> 'a t -> (string * Yojson.Safe.t) list

  (** All that have come in so far, by their names. *)
  val defined : definitions -> (string * Yojson.Safe.t) list
end
