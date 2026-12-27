(** Watches a request while functions of the application run for it, and tells the
    application what has become of the call in it. *)

type 'p finished = {
  principal : 'p;
  kind : [ `Tool | `Resource | `Prompt ];
  asked : string;
  name : string option;
  seconds : float;
  outcome : Call.outcome;
}

type 'p t

(** [start tell principal meth params] watches a request of [principal] from now
    on. Most requests call nothing: [tell] never hears of them. *)
val start : ('p finished -> unit) -> 'p -> string -> Jsonrpc.params -> 'p t

val principal : 'p t -> 'p

(** The name or the address that the request wants to call. [None] when it does not
    say one. *)
val asked : 'p t -> string option

(** [found t name]: this is what the application calls the one that the request has
    reached. [None], as in the beginning, is for none. *)
val found : 'p t -> string option -> unit

(** [attempt t fn] is [fn ()], which runs functions of the application. When that
    raises, the log says so, the call is {!over}, and this is [None]. It raises only
    [Cancelled], when somebody cancels the fiber. Then the call is over too. *)
val attempt : 'p t -> (unit -> 'a) -> 'a option

(** [prepare t what fn] is the same for something that comes before the call, and has
    the name [what] in the log. When the fiber was cancelled meanwhile, it raises
    [Cancelled], also if [fn] has not noticed. *)
val prepare : 'p t -> string -> (unit -> 'a) -> 'a option

(** [over t outcome] is the end of the call, and comes once. It returns when the
    application has heard of it. What that raises goes to the log. *)
val over : 'p t -> Call.outcome -> unit

(** [refuse t error] is [error], and the end of the call: the request gets no
    further. *)
val refuse : 'p t -> Jsonrpc.error -> Jsonrpc.error
