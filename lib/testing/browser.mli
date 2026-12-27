(** What a browser adds to a request. *)

(** [cookie visitor url] is the field [Cookie] with everything that [visitor] keeps for
    [url], also when it is [SameSite], or no field when that is nothing. *)
val cookie : Kirin_client.t -> Kirin_client.Url.t -> (string * string) list

(** See {!Kirin_testing.from_another_site}. *)
val from_another_site : Kirin_client.t -> string -> (string * string) list

(** See {!Kirin_testing.from_the_site_itself}. *)
val from_the_site_itself : string -> (string * string) list
