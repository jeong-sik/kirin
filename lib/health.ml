type status =
  | Healthy
  | Degraded of string
  | Unhealthy of string

type check = unit -> status

type t = {
  checks : (string * check) list;
  within : float;
  started : float;
  is_held_back : bool Atomic.t;
}

let create ?(within = 0.5) checks =
  let names = List.map fst checks in
  if List.compare_lengths (List.sort_uniq String.compare names) names <> 0 then
    invalid_arg "Kirin.Health.create: two checks have the same name";
  { checks; within; started = Time_compat.now (); is_held_back = Atomic.make false }

let set_ready t is_ready = Atomic.set t.is_held_back (not is_ready)

let run_check t (name, check) =
  let too_late () =
    Time_compat.sleep t.within;
    Unhealthy (Printf.sprintf "no answer within %gs" t.within)
  in
  match Eio.Fiber.first check too_late with
  | status -> (name, status)
  | exception exn when not (Eio.Fiber.is_cancelled ()) ->
    Logger.error "The health check %S raised %s" name (Printexc.to_string exn);
    (name, Unhealthy "the check failed")

let worst a b =
  match a, b with
  | Unhealthy _, _ -> a
  | _, Unhealthy _ -> b
  | Degraded _, _ -> a
  | Healthy, (Healthy | Degraded _) -> b

let check t =
  let results = Eio.Fiber.List.map (run_check t) t.checks in
  (List.fold_left worst Healthy (List.map snd results), results)

type not_ready =
  | Leaving
  | Held_back
  | Failing

let ready t req =
  if Request.server_is_leaving req then Error Leaving
  else if Atomic.get t.is_held_back then Error Held_back
  else
    match check t with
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

let handler t _req =
  let overall, results = check t in
  let http_status =
    match overall with
    | Healthy | Degraded _ -> `OK
    | Unhealthy _ -> `Service_unavailable
  in
  answer http_status
    [
      ("status", word overall);
      ("uptime", `Float (Time_compat.now () -. t.started));
      ("details", `Assoc (List.map details results));
    ]

let routes t =
  [
    Router.get "/live" live_handler;
    Router.get "/livez" live_handler;
    Router.get "/ready" (ready_handler t);
    Router.get "/readyz" (ready_handler t);
    Router.get "/health" (handler t);
    Router.get "/healthz" (handler t);
  ]
