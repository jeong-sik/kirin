(** The tasks, and the tokens of the programs that may ask for them, in a database. *)

type t
type error := Kirin_db.error

(** Makes the tables, or changes them to what this release needs. Raises [Failure] when that is
    not possible. *)
val create : Kirin_db.t -> t

(** The open ones come first. *)
val all : t -> (Task.t list, error) result

val add : t -> by:string -> string -> (Task.t, error) result

(** [None]: there is no such task. *)
val finish : t -> int -> (Task.t option, error) result

(** Says something whenever a task was added or finished, by whomever and through whichever
    door. *)
val changes : t -> unit Kirin.Hub.t

(** A secret with which a program can say that it works for [name]. Nobody can look it up
    later. *)
val new_token : t -> string -> (string, error) result

val owner_of_token : t -> string -> (string option, error) result

(** What to tell somebody who has asked, when the database has not answered. The log says
    more. *)
val what_to_say : error -> string

(** The same as a response. *)
val unavailable : error -> Kirin.Response.t
