(** Writing a schema as JSON Schema, see {!Schema.json_schema}. *)

open Schema_type

val json_schema : 'a t -> Yojson.Safe.t

(** {1 Several schemas in one document} *)

(** The schemas of a document that have a name. Each of them is there once, however many
    others refer to it. *)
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
