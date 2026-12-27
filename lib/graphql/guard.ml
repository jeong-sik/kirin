(* {!Kirin_graphql.execute} may be called without an event loop. Then there is no fiber that
   anybody could cancel. *)
let has_fiber () =
  match Eio.Fiber.is_cancelled () with
  | (_ : bool) -> true
  | exception Effect.Unhandled _ -> false

let failed what exn backtrace =
  if has_fiber () then Eio.Fiber.check ();
  Kirin.Logger.error ~backtrace "GraphQL: %s failed: %s" what (Printexc.to_string exn)

let run what call =
  match call () with
  | value -> Some value
  | exception exn ->
    failed what exn (Printexc.get_raw_backtrace ());
    None
