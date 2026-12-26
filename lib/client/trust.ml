module Certificate = X509.Certificate
module Extension = X509.Extension

type t =
  | System
  | Only of Certificate.t list
  | System_and of Certificate.t list

let system = System

(* The oldest version of certificates has no extensions, and so no place to say it. *)
let is_authority certificate =
  let extensions = Certificate.extensions certificate in
  match Extension.(find Basic_constraints extensions) with
  | Some (_, (is_authority, _)) -> is_authority
  | None -> Extension.is_empty extensions

let read pem =
  match Certificate.decode_pem_multiple pem with
  | Error (`Msg why) -> Error why
  | Ok [] -> Error "there is no certificate in it"
  | Ok all -> (
    match List.find_opt (fun certificate -> not (is_authority certificate)) all with
    | None -> Ok all
    | Some other ->
      Error
        (Format.asprintf "the certificate of %a is not that of an authority"
           X509.Distinguished_name.pp (Certificate.subject other)))

let only pem = Result.map (fun own -> Only own) (read pem)
let system_and pem = Result.map (fun own -> System_and own) (read pem)

(* An authority of a kind that x509 does not know is no reason to trust nobody. *)
let decode_known pem =
  Certificate.fold_decode_pem_multiple
    (fun known -> function Ok certificate -> certificate :: known | Error (`Msg _) -> known)
    [] pem

let read_those_of_the_system () =
  match Ca_certs.trust_anchors () with
  | Error (`Msg why) -> Error why
  (* Such as [Invalid_argument] for a variable without a value: "SSL_CERT_FILE=". *)
  | exception exn -> Error (Printexc.to_string exn)
  | Ok pem -> (
    match decode_known pem with
    | [] -> Error "the operating system has none"
    | _ :: _ as all -> Ok all)

(* It starts other programs, and would stop all fibers of the domain meanwhile. *)
let those_of_the_system () =
  Eio_unix.run_in_systhread ~label:"certificate authorities" read_those_of_the_system

let authorities = function
  | Only own -> Ok own
  | System -> those_of_the_system ()
  | System_and own -> Result.map (List.append own) (those_of_the_system ())
