type shared = Transport.shared

let share = Transport.share
let finish = Transport.finish

type protocol =
  | Http1
  | Http2
  | By_first_bytes

(* No request of HTTP/1.1 begins like that, but one with POST or PUT needs a second byte to
   show it. *)
let begins_with_http2 { Transport.shared = { timers; limits; _ }; input; _ } =
  match Timers.within timers limits.head (fun _ -> Http2.is_preface input) with
  | Ok is_http2 -> is_http2
  | Error `Timeout | (exception End_of_file) -> false

let serve shared ~peer ~protocol ~reset flow =
  Eio.Switch.run ~name:"connection" @@ fun sw ->
  let transport = Transport.create shared ~sw ~peer flow in
  match protocol with
  | Http1 -> Http1.serve transport ~reset
  | Http2 -> Http2.serve transport
  | By_first_bytes ->
    if Transport.await_first_byte transport ~is_first:true then
      if begins_with_http2 transport then Http2.serve transport
      else Http1.serve transport ~reset
