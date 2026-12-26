(** TLS 1.2 and 1.3, for servers and for clients. *)

(** [server certificate] is for the argument [tls] of [Kirin.start]:
    {[
      match
        Kirin_tls.Certificate.load ~chain:"/etc/ssl/example.com/fullchain.pem"
          ~key:"/etc/ssl/example.com/privkey.pem"
      with
      | Ok certificate -> Kirin.start ~port:443 ~tls:(Kirin_tls.server certificate) routes
      | Error error -> Format.eprintf "%a@." Kirin_tls.Certificate.pp_error error; exit 1
    ]}

    While the server runs it looks after the certificate ({!Certificate.watch}), and each
    connection gets the one that is current when it begins. *)
val server : Certificate.t -> Kirin_http.Secure.t

(** {1 The parts} *)

module Algorithms = Algorithms
module Certificate = Certificate
module Flow = Flow
