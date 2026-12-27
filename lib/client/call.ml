module Timers = Kirin_http.Timers

type client = {
  fibers : Fibers.t;
  connections : Connections.t;
  secure : Secure.t;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  mono_clock : Eio.Time.Mono.ty Eio.Resource.t;
  random : float -> float;
  cookies : Cookies.t option;
}

let client ~sw ~clock ~mono_clock ~random ~trust ~allow network =
  let fibers = Fibers.create ~sw in
  {
    fibers;
    connections = Connections.create fibers ~clock:mono_clock ~allow network;
    secure = Secure.create fibers trust ~clock;
    clock = (clock :> float Eio.Time.clock_ty Eio.Resource.t);
    mono_clock = (mono_clock :> Eio.Time.Mono.ty Eio.Resource.t);
    random;
    cookies = None;
  }

let with_cookies client = { client with cookies = Some (Cookies.create ()) }

let cookies client ~from url =
  match client.cookies with
  | None -> []
  | Some jar -> Cookies.find jar ~now:(Eio.Time.now client.clock) ~from url

let keep_cookies client url headers =
  Option.iter
    (fun jar -> Cookies.receive jar ~now:(Eio.Time.now client.clock) url headers)
    client.cookies

(* A limit ends up to one tick late. *)
let tick (limits : Limits.t) =
  let shortest = Float.min limits.connect (Float.min limits.silence limits.whole) in
  Float.min 1. (Float.max 0.01 (shortest /. 10.))

(* What a response means for the call. *)
type 'a verdict =
  | Final of ('a, Error.t) result
  | Elsewhere of Message.t
  | Later of float  (* another try in so many seconds *)

(* The failure of another response, which [use] has asked for, is not the one of this. *)
let final use (response : Body.t Response.t) =
  match use response with
  | result -> Final (Ok result)
  | exception (Error.Failed error as exn) when Body.has_failed_with response.body exn ->
    Final (Error error)

let try_until_it_counts client message ~sw ~(limits : Limits.t) ~redirects ~retries ~sent use =
  let failed reason = Error { Error.reason; sent = !sent } in
  let timers = Timers.create ~sw ~tick:(tick limits) client.mono_clock in
  let deadline = Timers.now timers +. limits.whole in
  (* How long to wait before the next try, if there is one. *)
  let pause ~tries ~at_least =
    if tries > retries then None
    else
      let seconds = Float.max at_least (Retry.pause ~random:client.random ~tries) in
      if Timers.now timers +. seconds < deadline then Some seconds else None
  in
  let asked_for headers =
    Retry.asked_for headers ~now:(Eio.Time.now client.clock) |> Option.value ~default:0.
  in
  let rec go whole (message : Message.t) ~redirects ~tries =
    let judge (response : Body.t Response.t) =
      keep_cookies client response.url response.headers;
      match if redirects > 0 then Redirect.next message response else None with
      | Some next -> Elsewhere next
      | None -> (
        match
          if Retry.is_for_now response.status then
            pause ~tries ~at_least:(asked_for response.headers)
          else None
        with
        | Some seconds -> Later seconds
        | None -> final (use whole) response)
    in
    let again seconds =
      Eio.Time.Mono.sleep client.mono_clock seconds;
      go whole message ~redirects ~tries:(tries + 1)
    in
    (* The cookies are those for this address. [message] goes on without them: after a
       redirect others may be the right ones. *)
    let cookies = cookies client ~from:(Message.from message) message.url in
    let complete = Message.with_cookies cookies message in
    match Attempt.run client.connections client.secure complete ~timers ~limits ~sent judge with
    | Ok (Final result) -> result
    | Ok (Elsewhere next) -> go whole next ~redirects:(redirects - 1) ~tries
    | Ok (Later seconds) -> again seconds
    | Error reason -> (
      match if Retry.may_pass reason then pause ~tries ~at_least:0. else None with
      | Some seconds -> again seconds
      | None -> failed reason)
  in
  match Timers.within timers limits.whole (fun whole -> go whole message ~redirects ~tries:1) with
  | Ok result -> result
  | Error `Timeout -> failed (Error.Timed_out Whole)

let run client message ~limits ~redirects ~retries use =
  let sent = ref false in
  let closing = Fibers.closing client.fibers in
  let result =
    if Eio.Promise.is_resolved closing then None
    else
      Eio.Fiber.first
        (fun () ->
          Eio.Switch.run ~name:"request" @@ fun sw ->
          Some (try_until_it_counts client message ~sw ~limits ~redirects ~retries ~sent use))
        (fun () ->
          Eio.Promise.await closing;
          None)
  in
  match result with
  | Some result -> result
  | None -> Error { Error.reason = Client_closed; sent = !sent }
