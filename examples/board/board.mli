(** One list of tasks with three doors: pages for people, JSON for programs, and tools for
    language models. Whoever changes something, the others see it at once. *)

val routes : Kirin_db.t -> Kirin.Router.route list
