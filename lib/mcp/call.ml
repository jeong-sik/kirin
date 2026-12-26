(* What a function of the application gets besides its input. *)

type progress = { value : float; total : float option; message : string option }

(* [report] never waits, and every domain can call it. *)
type 'p t = { principal : 'p; report : progress -> unit }

let principal t = t.principal

let progress t ?total ?message value =
  Option.iter (Content.check_utf_8 ~fn:"progress") message;
  t.report { value; total; message }
