(* with module Posts : sig val find : 'a end *)
(** Values that are kept in the memory of this process.

    {[
      let posts = Cache.create ~default_ttl:60. ()

      let post db id =
        Cache.get_or_set_result posts id (fun () -> Posts.find db id)
    ]}

    When a hundred requests need the same post at the same time, one of them asks
    the database, and the others wait for its answer. When the database cannot be
    reached, they all get the [Error], and the next request asks again.

    Keys are compared by what they contain, so a tuple such as [("post", 7, "ko")]
    is a key. It has to name everything that the value depends on, for example the
    user, if the value is not the same for everybody. All requests get the same
    value, so it should be one that does not change.

    All domains can use a cache, also before the server starts. *)

type ('k, 'v) t

(** [create ()] is an empty cache for [max_size] entries (default: 1000). One
    more, and the entry goes that was not used for the longest time.

    An entry is as good as gone after [default_ttl] seconds (default: never). Its
    memory is free when somebody asks for it again, or when it is the one that was
    not used for the longest time.
    @param clock for tests (default: the clock of the system that only goes
      forward)
    @raise Invalid_argument if [max_size] is negative, or if [default_ttl] is not
      a number. *)
val create :
  ?clock:_ Eio.Time.Mono.t -> ?max_size:int -> ?default_ttl:float -> unit -> ('k, 'v) t

(** [get cache key] is the value of [key], if there is one. *)
val get : ('k, 'v) t -> 'k -> 'v option

(** [set cache key value] keeps [value] for [ttl] seconds instead of
    [default_ttl]. With [infinity] it is for good, and with 0 or less it is gone at
    once.
    @raise Invalid_argument if [ttl] is not a number. *)
val set : ?ttl:float -> ('k, 'v) t -> 'k -> 'v -> unit

(** [get_or_set cache key compute] is the value of [key]. If there is none, it is
    [compute ()], which is then kept as {!set} does.

    Of all callers that need [key] at the same time, one runs [compute]. Its result
    is for all of them. If it raises, they all get the exception, nothing is kept,
    and the next caller tries again. If its request ends early, because the client
    has gone for example, another one of them runs its own [compute].

    Whatever [compute] returns is kept, also [None] and [Error]. For a function that
    can fail, such as one that asks a database, there is {!get_or_set_result}.

    [compute] must not ask for [key] again. It would wait for itself.
    @raise Invalid_argument if [ttl] is not a number. *)
val get_or_set : ?ttl:float -> ('k, 'v) t -> 'k -> (unit -> 'v) -> 'v

(** [get_or_set_result cache key compute] is the same, but only an [Ok] is kept. An
    [Error] goes to the ones who wait for it, and the next caller tries again. [Ok None]
    is an [Ok]: when somebody adds what was not there, {!remove} its key. *)
val get_or_set_result :
  ?ttl:float ->
  ('k, ('v, 'e) result) t ->
  'k ->
  (unit -> ('v, 'e) result) ->
  ('v, 'e) result

(** {1 When something has changed}

    Call these after the change. A [compute] that runs at that moment may have read
    the old state. Its result still goes to the ones who wait for it, but is not
    kept, and who asks from now on gets a new one. {!set} does the same for its
    key. *)

(** [remove cache key] is [true] if there was a value. *)
val remove : ('k, 'v) t -> 'k -> bool

(** [remove_if cache chosen] removes each entry for which [chosen key value] is
    [true]. It looks at all of them. *)
val remove_if : ('k, 'v) t -> ('k -> 'v -> bool) -> unit

val clear : ('k, 'v) t -> unit

(** {1 Numbers} *)

type stats = {
  hits : int;  (** How often there was a value. *)
  misses : int;  (** How often there was none. *)
  evictions : int;  (** Entries that went because the cache was full. *)
  expirations : int;  (** Entries that were too old when somebody asked. *)
  current_size : int;  (** With the entries that are too old, but still there. *)
  max_size : int;
}

val stats : ('k, 'v) t -> stats
