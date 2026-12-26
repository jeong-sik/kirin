type kind = [ `Tool | `Resource | `Prompt ]

type 'p finished = {
  principal : 'p;
  kind : kind;
  asked : string;
  name : string option;
  seconds : float;
  outcome : Call.outcome;
}

type 'p t = {
  caller : 'p;
  kind : kind option;  (* none for a request that is no call *)
  asked : string option;
  since : Mtime_clock.counter;
  tell : 'p finished -> unit;
  mutable found : string option;
}

(* What a request calls, and the parameter that says which one. *)
let call_of : string -> (kind * string) option = function
  | "tools/call" -> Some (`Tool, "name")
  | "resources/read" -> Some (`Resource, "uri")
  | "prompts/get" -> Some (`Prompt, "name")
  | _ -> None

let start tell caller meth params =
  let call = call_of meth in
  let asked =
    match Option.bind call (fun (_, key) -> List.assoc_opt key params) with
    | Some (`String text) -> Some text
    | Some _ | None -> None
  in
  { caller; kind = Option.map fst call; asked; since = Mtime_clock.counter (); tell; found = None }

let principal t = t.caller
let asked t = t.asked
let found t name = t.found <- name

(* "the tool forecast" *)
let in_words t =
  let kind =
    match t.kind with
    | Some `Tool -> "tool"
    | Some `Resource -> "resource"
    | Some `Prompt -> "prompt"
    | None -> "request"
  in
  String.concat " " ("the" :: kind :: Option.to_list t.found)

let log_failure what exn backtrace =
  Kirin.Logger.error "MCP: %s failed: %s\n%s" what (Printexc.to_string exn)
    (Printexc.raw_backtrace_to_string backtrace)

(* A test may call a handler without an event loop. Then there is no fiber that
   anybody could cancel. *)
let has_fiber () =
  match Eio.Fiber.is_cancelled () with
  | (_ : bool) -> true
  | exception Effect.Unhandled _ -> false

(* Raises [Cancelled] when somebody cancels this fiber. An exception does not tell:
   code that is cancelled may turn [Cancelled] into an exception of its own, and
   [Cancelled] also comes out of other work that it has waited for. *)
let check_fiber () = if has_fiber () then Eio.Fiber.check ()

(* Whoever writes an audit has to hear of a call even when its client has left. *)
let protect fn = if has_fiber () then Eio.Cancel.protect fn else fn ()

let over t outcome =
  let tell kind =
    let seconds = Mtime.Span.to_float_ns (Mtime_clock.count t.since) /. 1e9 in
    let asked = Option.value t.asked ~default:"" in
    t.tell { principal = t.caller; kind; asked; name = t.found; seconds; outcome }
  in
  match protect (fun () -> Option.iter tell t.kind) with
  | () -> ()
  | exception exn -> log_failure "on_finished" exn (Printexc.get_raw_backtrace ())

let refuse t (error : Jsonrpc.error) =
  over t (Call.Refused error.message);
  error

(* [what ()] has failed when [fn] raises. *)
let guard t ~what fn =
  match fn () with
  | value -> Some value
  | exception exn ->
    let backtrace = Printexc.get_raw_backtrace () in
    (match check_fiber () with
     | () -> ()
     | exception cancelled -> over t Call.Cancelled; raise cancelled);
    log_failure (what ()) exn backtrace;
    over t (Call.Raised (exn, backtrace));
    None

let attempt t fn = guard t ~what:(fun () -> in_words t) fn

(* The client may have left meanwhile, and [fn] need not have noticed. Then the call
   does not begin, and here is the last place to say so: a cancelled switch starts no
   fiber. *)
let prepare t what fn =
  guard t ~what:(fun () -> what) (fun () ->
    let value = fn () in
    check_fiber ();
    value)
