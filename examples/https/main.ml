(** A site with HTTPS on your own machine, and what happens to visitors without it.

    {v
    dune exec examples/https/main.exe
    curl --cacert .certificate/kirin-authority.pem https://localhost:8443/
    curl --cacert .certificate/kirin-authority.pem --location http://localhost:8080/
    v}

    The first start puts a certificate into the directory [.certificate], and the next
    ones take it from there. A browser shows a warning until it was told to trust
    [kirin-authority.pem]. A site that everybody can reach has a certificate that others
    have signed: {!Kirin_tls.Certificate.load} reads it. *)

module Certificate = Kirin_tls.Certificate

let site = "https://localhost:8443"

let routes =
  Kirin.router [ Kirin.get "/" (fun _ -> Kirin.text "Nobody on the way can read this.\n") ]

let serve certificate =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  Eio.Fiber.both
    (fun () -> Kirin.run ~sw ~env ~port:8443 ~tls:(Kirin_tls.server certificate) routes)
    (fun () -> Kirin.run ~sw ~env ~port:8080 (Kirin.moved_to site))

let () =
  match Certificate.generate ~directory:".certificate" [ "localhost"; "127.0.0.1" ] with
  | Ok certificate -> serve certificate
  | Error error -> Format.eprintf "%a@." Certificate.pp_error error; exit 1
