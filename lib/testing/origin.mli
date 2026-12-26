(** Where a server is: a scheme, a host and a port. *)

(** [of_string text] is the URL ["https://accounts.example/"] for the text
    ["https://accounts.example"].
    @raise Invalid_argument if [text] is none, or goes on with a path. *)
val of_string : string -> Kirin_client.Url.t

(** The text of it, without the path of the URL. *)
val to_string : Kirin_client.Url.t -> string
