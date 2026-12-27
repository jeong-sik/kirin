(** What a route says about itself: {!Api} makes it, {!Router} keeps it, and {!Openapi}
    writes it. *)

(** {1 What it reads} *)

type any = Schema.Private.any = Any : 'a Schema.t -> any
type place = In_path | In_query | In_header

(** How a value stands there: as a text, as one text for each item of a list, or as a text
    that is JSON. *)
type written = As_text | As_items | As_json

type parameter = {
  place : place;
  name : string;
  schema : any;
  is_required : bool;
  description : string option;
  written : written;
}

type form_field = {
  name : string;
  schema : any;
  is_required : bool;
  description : string option;
  carried : Schema.Private.carried;
}

type body = Json_body of any | Form_body of form_field list

(** See {!Api.credentials}. *)
type credentials = Authorization of string | Header of string | Cookie of string

(** What one input has declared. *)
type part =
  | Parameters : place * 'a Schema.fields -> part
  | Json : 'a Schema.t -> part
  | Form : 'a Schema.fields -> part
  | One_of : credentials list -> part

(** @raise Invalid_argument if a document cannot have the name, see {!Api.custom}. *)
val check_credentials : credentials -> unit

(** {1 What it answers} *)

type content =
  | Nothing
  | Json_content of any
  | Other_content of string  (** A media type, or a range such as [image/*]. *)
  | Problem

type answer = { status : Http.Status.t; description : string option; content : content }

(** ["application/json"] *)
val json_type : string

(** [None] when there is no body. *)
val media_type : content -> string option

(** Whether a {!Response.problem} can have the status. *)
val is_error : Http.Status.t -> bool

(** The JSON of a {!Response.problem}, with the errors of {!Input.response}. *)
val problem_schema : unit Schema.t

(** ["text/html"], the type of a problem for a client that asks for a page, see
    {!Response.to_http}. *)
val problem_page_type : string

(** {1 All of it} *)

(** The methods that a document can have. *)
type meth = [ `DELETE | `GET | `HEAD | `OPTIONS | `PATCH | `POST | `PUT | `TRACE ]

type t = private {
  meth : meth;
  summary : string option;
  description : string option;
  tags : string list;
  id : string option;
  parameters : parameter list;
  body : body option;
  credentials : credentials list list;  (** One of each list. *)
  answers : answer list;
}

(** @raise Invalid_argument
      for a mistake that {!Api} describes. The text has the method and [pattern]. *)
val make :
  meth ->
  pattern:string ->
  ?summary:string ->
  ?description:string ->
  ?tags:string list ->
  ?id:string ->
  part list ->
  answer list ->
  t

(** [check_path ~pattern names t]: the parameters of [pattern] are [names], and a route has
    to read all of them, and no others.
    @raise Invalid_argument if [t] does not. *)
val check_path : pattern:string -> string list -> t -> unit

(** [refuse meth pattern why] raises [Invalid_argument] for this route. *)
val refuse : meth -> string -> string -> 'a
