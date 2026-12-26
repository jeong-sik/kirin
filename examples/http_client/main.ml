(** A server that asks other servers.

    - [GET /releases/ocaml/ocaml] asks the API of GitHub for the last release of a
      project.
    - [GET /count] passes an event stream on while it arrives, as a page in front of a
      language model does. The stream comes from another route of this server, so the
      example needs no account anywhere.

    Run with: dune exec examples/http_client/main.exe *)

let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let client = Kirin_client.create ~sw ~env () in
  Kirin.run ~sw ~env ~port:App.port (App.routes client)
