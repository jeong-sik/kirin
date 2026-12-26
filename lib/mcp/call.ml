(* What a function of the application gets besides its input, and what becomes of
   the call. *)

type progress = { value : float; total : float option; message : Content.members }

(* [report] never waits, and every domain can call it. *)
type 'p t = { principal : 'p; report : progress -> unit }

let principal t = t.principal

let progress t ?total ?message value =
  t.report { value; total; message = Content.optional ~fn:"progress" "message" message }

type outcome =
  | Answered
  | Failed of string
  | Refused of string
  | Raised of exn * Printexc.raw_backtrace
  | Cancelled
