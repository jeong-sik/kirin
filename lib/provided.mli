(** What {!Middleware.provide} has made known to a fiber. Eio does not say which variables
    a fiber has, so this keeps a list of them, for code that goes on in another domain. *)

(** [inside key value fn] is [fn ()], for which [Eio.Fiber.get key] is [value]. *)
val inside : 'a Eio.Fiber.key -> 'a -> (unit -> 'b) -> 'b

(** [carried fn] is [fn], for which all that is provided here is there wherever it is
    called. *)
val carried : (unit -> 'a) -> unit -> 'a
