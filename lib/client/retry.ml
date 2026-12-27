let is_for_now : Http.Status.t -> bool = function
  | `Too_many_requests | `Bad_gateway | `Service_unavailable | `Gateway_timeout -> true
  | _ -> false

let may_pass : Error.reason -> bool = function
  | Unknown_host | Cannot_connect _ | No_tls Ended | Timed_out Connect | Connection_lost -> true
  | Bad_url _ | Bad_method | Bad_header _ | Forbidden_address | No_authorities _ | Untrusted _
  | No_tls (Not_tls | Failed _)
  | Timed_out (Silence | Whole)
  | Bad_response _ | Too_large _ | Client_closed ->
    false

let first_pause = 0.5
let longest_pause = 30.

(* Two processes that start with the same numbers would wait for the same time. *)
let state = Domain.DLS.new_key Random.State.make_self_init
let by_chance limit = Random.State.float (Domain.DLS.get state) limit

let pause ~random ~tries =
  let longest = Float.min longest_pause (first_pause *. (2. ** Float.of_int (tries - 1))) in
  let half = longest /. 2. in
  half +. random half

let is_digit = function '0' .. '9' -> true | _ -> false

let asked_for headers ~now =
  match Http.Header.get headers "retry-after" with
  | None | Some "" -> None
  | Some text when String.for_all is_digit text -> Some (float_of_string text)
  | Some date ->
    Kirin_http.Date.parse date |> Option.map (fun time -> Float.max 0. (time -. now))
