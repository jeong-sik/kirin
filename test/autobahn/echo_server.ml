(* Sends every message back. usage: echo_server.exe PORT *)

(* The longest message of the test suite. *)
let max_message = 16 * 1024 * 1024

let echo req =
  Kirin.Websocket.upgrade ~origins:`Any ~max_message req (fun ws ->
    Kirin.Websocket.iter (Kirin.Websocket.send ws) ws)

let () =
  Kirin.Logger.configure ~min_level:Kirin.Logger.Warn ();
  Kirin.start ~port:(int_of_string Sys.argv.(1)) echo
