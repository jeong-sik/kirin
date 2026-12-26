type status =
  | Healthy
  | Degraded of string
  | Unhealthy of string

type check = unit -> status

type dependency = {
  name : string;
  check : check;
  (* What the check that is running now will say. *)
  running : status Eio.Promise.t option Atomic.t;
}

type t = {
  dependencies : dependency list;
  within : float;
  build : (string * string) list;
  started : float;
  is_held_back : bool Atomic.t;
}

let create ?(within = 0.5) ?(build = []) checks =
  let refuse_twice what all =
    let names = List.map fst all in
    if List.compare_lengths (List.sort_uniq String.compare names) names <> 0 then
      invalid_arg (Printf.sprintf "Kirin.Health.create: two %s have the same name" what)
  in
  refuse_twice "checks" checks;
  refuse_twice "parts of build" build;
  let dependency (name, check) = { name; check; running = Atomic.make None } in
  {
    dependencies = List.map dependency checks;
    within;
    build;
    started = Time_compat.now ();
    is_held_back = Atomic.make false;
  }

let set_ready t is_ready = Atomic.set t.is_held_back (not is_ready)

(* Runs the check, and has an answer after [within] seconds at the latest. A check
   that cannot be cancelled then, such as a statement that a database does not
   answer, goes on, and this does not return before it has ended. *)
let run t { name; check; running } ~answer ~resolve =
  let say status = ignore (Eio.Promise.try_resolve resolve status : bool) in
  let too_late () =
    if not (Eio.Promise.is_resolved answer) then begin
      Time_compat.sleep t.within;
      say (Unhealthy (Printf.sprintf "no answer within %gs" t.within))
    end
  in
  Fun.protect ~finally:(fun () -> Atomic.set running None) @@ fun () ->
  try Eio.Fiber.first (fun () -> say (check ())) too_late
  with exn ->
    say (Unhealthy "the check failed");
    Eio.Fiber.check ();
    Logger.error "The health check %S raised %s" name (Printexc.to_string exn)

(* A check runs in the background, so that nobody has to wait for its end, and once
   for all who ask while it does. *)
let rec ask t req dependency =
  match Atomic.get dependency.running with
  | Some answer -> Eio.Promise.await answer
  | None ->
    let answer, resolve = Eio.Promise.create () in
    if Atomic.compare_and_set dependency.running None (Some answer) then begin
      let has_begun = ref false in
      Fun.protect
        (fun () ->
          Request.background req (fun () ->
            has_begun := true;
            run t dependency ~answer ~resolve))
        ~finally:(fun () ->
          if not !has_begun then begin
            Atomic.set dependency.running None;
            Eio.Promise.resolve resolve (Unhealthy "the server has stopped")
          end);
      Eio.Promise.await answer
    end
    else ask t req dependency

let worst a b =
  match a, b with
  | Unhealthy _, _ -> a
  | _, Unhealthy _ -> b
  | Degraded _, _ -> a
  | Healthy, (Healthy | Degraded _) -> b

let check t req =
  let results =
    Eio.Fiber.List.map
      (fun dependency -> (dependency.name, ask t req dependency))
      t.dependencies
  in
  (List.fold_left worst Healthy (List.map snd results), results)

type not_ready =
  | Leaving
  | Held_back
  | Failing

let ready t req =
  if Request.server_is_leaving req then Error Leaving
  else if Atomic.get t.is_held_back then Error Held_back
  else
    match check t req with
    | (Healthy | Degraded _), _ -> Ok ()
    | Unhealthy _, _ -> Error Failing

(* What was true a moment ago is of no use to anybody. *)
let answer status fields =
  Response.json ~status (`Assoc fields) |> Response.with_header "cache-control" "no-store"

let live_handler (_ : Request.t) = answer `OK [ ("status", `String "alive") ]

let ready_handler t req =
  match ready t req with
  | Ok () -> answer `OK [ ("status", `String "ready") ]
  | Error why ->
    let reason =
      match why with
      | Leaving -> "stopping"
      | Held_back -> "held_back"
      | Failing -> "unhealthy"
    in
    answer `Service_unavailable [ ("status", `String "not_ready"); ("reason", `String reason) ]

let word = function
  | Healthy -> `String "healthy"
  | Degraded _ -> `String "degraded"
  | Unhealthy _ -> `String "unhealthy"

let details (name, status) =
  let error =
    match status with
    | Healthy -> `Null
    | Degraded why | Unhealthy why -> `String why
  in
  (name, `Assoc [ ("status", word status); ("error", error) ])

let handler t req =
  let overall, results = check t req in
  let http_status =
    match overall with
    | Healthy | Degraded _ -> `OK
    | Unhealthy _ -> `Service_unavailable
  in
  let build = List.map (fun (name, text) -> (name, `String text)) t.build in
  answer http_status
    (List.concat
       [ [ ("status", word overall) ];
         (if build = [] then [] else [ ("build", `Assoc build) ]);
         [ ("uptime", `Float (Time_compat.now () -. t.started));
           ("details", `Assoc (List.map details results)) ] ])

let routes t =
  [
    Router.get "/live" live_handler;
    Router.get "/livez" live_handler;
    Router.get "/ready" (ready_handler t);
    Router.get "/readyz" (ready_handler t);
    Router.get "/health" (handler t);
    Router.get "/healthz" (handler t);
  ]
