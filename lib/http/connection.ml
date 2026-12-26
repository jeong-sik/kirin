type shared = Transport.shared

let share = Transport.share
let finish = Transport.finish

let serve shared ~peer ~reset flow =
  Eio.Switch.run ~name:"connection" @@ fun sw ->
  Http1.serve (Transport.create shared ~sw ~peer flow) ~reset
