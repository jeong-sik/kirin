let () = Generator.choose ()

type error =
  | Unreadable of { file : string; reason : string }
  | Invalid of { file : string; reason : string }
  | Unusable of string
  | Unwritable of { file : string; reason : string }
  | Ended of Ptime.t

let pp_error ppf = function
  | Unreadable { file; reason } -> Format.fprintf ppf "%s cannot be read: %s" file reason
  | Invalid { file; reason } -> Format.fprintf ppf "%s cannot be used: %s" file reason
  | Unusable reason -> Format.fprintf ppf "the certificate cannot be used: %s" reason
  | Unwritable { file; reason } -> Format.fprintf ppf "%s cannot be written: %s" file reason
  | Ended time ->
    Format.fprintf ppf "the certificate has ended on %a, and nobody has renewed it"
      (Ptime.pp_rfc3339 ~tz_offset_s:0 ()) time

type pair = {
  shown : X509.Certificate.t list * X509.Private_key.t;
  validity : Ptime.t * Ptime.t;  (* of the first certificate: from when, until when *)
}

type files = {
  chain : string;
  key : string;
}

(* What tells a file from the one that was there before: its device and inode, its
   size, and when it was written. Renewing makes a new file, or writes into the old
   one. *)
type version = int * int * int * float

(* A name that a certificate can have. *)
type name =
  | Host of [ `host ] Domain_name.t
  | Address of Ipaddr.t

type source =
  | Loaded of files * (version * version) option  (* when they were read, if that is known *)
  | Generated of { names : name list; directory : string option }

type t = {
  source : source;
  pair : pair Atomic.t;
}

let ( let* ) = Result.bind
let current t = (Atomic.get t.pair).shown
let valid_until t = snd (Atomic.get t.pair).validity

(* Files *)

let of_system file fn ~error =
  match fn () with
  | value -> Ok value
  | exception Unix.Unix_error (why, _, _) -> Error (error file (Unix.error_message why))
  | exception Sys_error reason -> Error (error file reason)

let unreadable file reason = Unreadable { file; reason }
let unwritable file reason = Unwritable { file; reason }

let read file =
  of_system file ~error:unreadable @@ fun () ->
  In_channel.with_open_bin file In_channel.input_all

let version { chain; key } =
  let of_file file : (version, error) result =
    of_system file ~error:unreadable @@ fun () ->
    let { Unix.st_dev; st_ino; st_size; st_mtime; _ } = Unix.stat file in
    st_dev, st_ino, st_size, st_mtime
  in
  let* chain = of_file chain in
  let* key = of_file key in
  Ok (chain, key)

(* Whoever reads [file] sees the old text or the new one. The permissions are there
   from the start, so at no time can others read a key. *)
let write file ~permissions text =
  of_system file ~error:unwritable @@ fun () ->
  let next = file ^ ".new" in
  if Sys.file_exists next then Sys.remove next;
  Out_channel.with_open_gen [ Open_wronly; Open_creat; Open_excl; Open_binary ] permissions next
    (fun channel ->
      Out_channel.output_string channel text;
      (* A full disk is noticed here. [with_open_gen] would say nothing of it. *)
      Out_channel.close channel);
  Sys.rename next file

(* Certificates *)

(* The library tests whether all of it belongs together, as it does when a
   connection begins. *)
let pair chain key =
  let shown = chain, key in
  let config =
    Tls.Config.server ~ciphers:Algorithms.ciphers ~groups:Algorithms.groups
      ~certificates:(`Single shown) ()
  in
  match chain, config with
  | certificate :: _, Ok (_ : Tls.Config.server) ->
    Ok { shown; validity = X509.Certificate.validity certificate }
  | [], Ok _ -> Error (Unusable "there is none")
  | _, Error (`Msg reason) -> Error (Unusable reason)

let read_pair files =
  let decode decoder file =
    let* text = read file in
    Result.map_error (fun (`Msg reason) -> Invalid { file; reason }) (decoder text)
  in
  let* chain = decode X509.Certificate.decode_pem_multiple files.chain in
  let* () =
    if chain = [] then Error (Invalid { file = files.chain; reason = "it has no certificate" })
    else Ok ()
  in
  let* key = decode X509.Private_key.decode_pem files.key in
  pair chain key

let load ~chain ~key =
  let files = { chain; key } in
  (* First the version: when a file changes in between, the next look sees it. *)
  let version = version files in
  let* pair = read_pair files in
  Ok { source = Loaded (files, Result.to_option version); pair = Atomic.make pair }

(* Making certificates *)

let days n = Ptime.Span.of_int_s (n * 24 * 60 * 60)
let lifetime = days 365
let renewed_before_the_end = days 30

(* The clocks of some clients are behind. *)
let valid_before_now = days 1

(* Whether clients accept it [now], and for so long after that. *)
let is_good { validity = from, until; shown = _ } ~now ~for_another =
  (not (Ptime.is_later from ~than:now))
  && Ptime.Span.compare (Ptime.diff until now) for_another >= 0

let name_of text =
  let refuse why =
    invalid_arg (Printf.sprintf "Kirin_tls.Certificate.generate: %S: %s" text why)
  in
  match Ipaddr.of_string text with
  | Ok address -> Address address
  | Error (`Msg _) -> (
    match Result.bind (Domain_name.of_string text) Domain_name.host with
    (* "" and ".", the root of all names *)
    | Ok host when Domain_name.count_labels host = 0 -> refuse "no host has this name"
    | Ok host -> Host host
    | Error (`Msg why) -> refuse why)

let has certificate = function
  | Host host -> X509.Certificate.supports_hostname certificate host
  | Address address -> X509.Certificate.supports_ip certificate address

let alternative_names names =
  let hosts, addresses =
    List.partition_map
      (function
        | Host host -> Left (Domain_name.to_string host)
        | Address address -> Right (Ipaddr.to_octets address))
      names
  in
  let add kind values names =
    match values with
    | [] -> names
    | _ :: _ -> X509.General_name.add kind values names
  in
  X509.General_name.empty |> add DNS hosts |> add IP addresses

(* Who somebody is in a certificate. Clients look only for the alternative names
   there, and this text may have no more than 64 characters. So it says what the
   certificate is, and not for whom. *)
let called text =
  X509.Distinguished_name.[ Relative_distinguished_name.singleton (CN (Common_name.v text)) ]

let the_authority = called "Authority made by kirin for one server"
let the_server = called "Server with a certificate made by kirin"

(* What [signer] states about the owner of [key]. Every authority from here has the
   same name, and clients may know an old one: the identifiers of the keys tell
   which one it was. *)
let sign ~valid_from ~valid_until ~signer key subject extensions =
  let identifier key = X509.Public_key.id (X509.Private_key.public key) in
  let own = identifier key and of_signer = Some (identifier signer), X509.General_name.empty, None in
  let extensions =
    X509.Extension.(
      extensions |> add Subject_key_id (false, own) |> add Authority_key_id (false, of_signer))
  in
  let* request =
    X509.Signing_request.create subject key |> Result.map_error (fun (`Msg why) -> Unusable why)
  in
  X509.Signing_request.sign request ~valid_from ~valid_until ~extensions signer the_authority
  |> Result.map_error (fun why ->
       Unusable (Format.asprintf "%a" X509.Validation.pp_signature_error why))

let make names ~now =
  match Ptime.sub_span now valid_before_now, Ptime.add_span now lifetime with
  | None, _ | _, None -> Error (Unusable "no certificate can have the time of now")
  | Some valid_from, Some valid_until ->
    let signer = X509.Private_key.generate `P256 and key = X509.Private_key.generate `P256 in
    let sign = sign ~valid_from ~valid_until ~signer in
    let names = alternative_names names in
    let* authority =
      sign signer the_authority
        X509.Extension.(
          singleton Basic_constraints (true, (true, Some 0))
          |> add Key_usage (true, [ `Key_cert_sign ]))
    in
    let* server =
      sign key the_server
        X509.Extension.(
          singleton Basic_constraints (true, (false, None))
          |> add Subject_alt_name (false, names)
          |> add Key_usage (true, [ `Digital_signature ])
          |> add Ext_key_usage (false, [ `Server_auth ]))
    in
    pair [ server; authority ] key

(* Nobody else gives a file these names. A certificate that somebody has paid for
   must not be replaced because of a wrong directory. *)
let files_in directory =
  {
    chain = Filename.concat directory "kirin-certificate.pem";
    key = Filename.concat directory "kirin-key.pem";
  }

let authority_in directory = Filename.concat directory "kirin-authority.pem"
let lock_in directory = Filename.concat directory "kirin.lock"

let make_directory directory =
  of_system directory ~error:unwritable @@ fun () ->
  try Unix.mkdir directory 0o755 with Unix.Unix_error (EEXIST, _, _) -> ()

(* The system gives the lock on a file to a program and not to one of its threads, so they
   need another one. *)
let in_this_program = Mutex.create ()

let rec wait_for lock =
  try Unix.lockf lock F_LOCK 0 with Unix.Unix_error (EINTR, _, _) -> wait_for lock

(* Runs [fn] while nobody else does this with the same directory. *)
let alone directory fn =
  let on_lock fn = of_system (lock_in directory) ~error:unwritable fn in
  Mutex.protect in_this_program @@ fun () ->
  let* lock =
    on_lock (fun () ->
      Unix.openfile (lock_in directory) [ O_RDWR; O_CREAT; O_CLOEXEC ] 0o600)
  in
  (* To close the file is to give the lock back. *)
  Fun.protect ~finally:(fun () -> Unix.close lock) @@ fun () ->
  let* () = on_lock (fun () -> wait_for lock) in
  fn ()

let keep directory { shown = chain, key; validity = _ } =
  let files = files_in directory in
  let* () = write files.key ~permissions:0o600 (X509.Private_key.encode_pem key) in
  let certificates file certificates =
    write file ~permissions:0o644 (X509.Certificate.encode_pem_multiple certificates)
  in
  let* () = certificates (authority_in directory) (List.tl chain) in
  certificates files.chain chain

let kept directory names ~now ~for_another =
  match read_pair (files_in directory) with
  | Ok ({ shown = certificate :: _, _; _ } as pair)
    when List.for_all (has certificate) names && is_good pair ~now ~for_another -> Some pair
  | Ok _ | Error _ -> None

(* Whether clients find in [directory] what they have to trust. *)
let names_the_authority directory { shown = chain, _; validity = _ } =
  read (authority_in directory) = Ok (X509.Certificate.encode_pem_multiple (List.tl chain))

(* The pair of [directory]. When there is none that is good for a while, it is what [make]
   gives. Of several programs, all get what the first one has made. *)
let from_directory directory names ~now ~make =
  let look () = kept directory names ~now ~for_another:renewed_before_the_end in
  match look () with
  (* This changes nothing, so the directory may be read-only. *)
  | Some pair when names_the_authority directory pair -> Ok pair
  | Some _ | None ->
    let* () = make_directory directory in
    alone directory @@ fun () ->
    let* pair = match look () with Some pair -> Ok pair | None -> make () in
    let* () = keep directory pair in
    Ok pair

let generate ?now ?directory names =
  let now = match now with Some now -> now | None -> Ptime_clock.now () in
  if names = [] then invalid_arg "Kirin_tls.Certificate.generate: no names";
  let names = List.map name_of names in
  let make () = make names ~now in
  let* pair =
    match directory with
    | None -> make ()
    | Some directory -> (
      match from_directory directory names ~now ~make with
      | Ok _ as pair -> pair
      | Error problem ->
        (* The old one may be good for some days more, and [watch] tries again. *)
        Option.to_result ~none:problem
          (kept directory names ~now ~for_another:Ptime.Span.zero))
  in
  Ok { source = Generated { names; directory }; pair = Atomic.make pair }

(* While the server runs *)

let between_looks = 60.

(* The disk may be on the network, and slow. Others go on meanwhile. *)
let on_disk fn = Eio_unix.run_in_systhread ~label:"certificate" fn

(* [told] is the end of a certificate that [on_problem] has heard of. *)
let tell_of_end t ~clock ~on_problem ~told =
  let time = valid_until t in
  let has_ended = Eio.Time.now clock > Ptime.to_float_s time in
  if has_ended && not (Option.equal Ptime.equal told (Some time)) then on_problem (Ended time);
  if has_ended then Some time else told

(* Reads the files, unless they are the ones that were [seen]. The first result is what was
   seen now. That is nothing when they could not be read: somebody may put that right, and
   no version tells of it. *)
let look files ~seen =
  match version files with
  | Error problem -> None, Some (Error problem)
  | Ok now when seen = Some now -> seen, None
  | Ok now -> (
    match read_pair files with
    | Error (Unreadable _) as result -> None, Some result
    | (Ok _ | Error (Invalid _ | Unusable _ | Unwritable _ | Ended _)) as result ->
      Some now, Some result)

let watch_files t files ~seen ~clock ~on_problem =
  (* [last] is the problem that the last files had. *)
  let rec go ~seen ~last ~told =
    let told = tell_of_end t ~clock ~on_problem ~told in
    Eio.Time.sleep clock between_looks;
    match on_disk (fun () -> look files ~seen) with
    | seen, None -> go ~seen ~last ~told
    | seen, Some (Ok pair) ->
      Atomic.set t.pair pair;
      go ~seen ~last:None ~told
    | seen, Some (Error problem) ->
      if Option.is_some seen || last <> Some problem then on_problem problem;
      go ~seen ~last:(Some problem) ~told
  in
  go ~seen ~last:None ~told:None

(* First it is kept, and then shown: clients find the new authority in the
   directory. *)
let renew t names directory ~now =
  (* Not in the thread below: an application may have chosen a generator of random numbers
     that only one thread can use. *)
  let* made = make names ~now in
  let* pair =
    match directory with
    | None -> Ok made
    | Some directory ->
      on_disk (fun () -> from_directory directory names ~now ~make:(fun () -> Ok made))
  in
  Atomic.set t.pair pair;
  Ok ()

let watch_end t names directory ~clock ~on_problem =
  let rec go ~last ~told =
    let told = tell_of_end t ~clock ~on_problem ~told in
    Eio.Time.sleep clock between_looks;
    let is_good = is_good (Atomic.get t.pair) ~for_another:renewed_before_the_end in
    let problem =
      match Ptime.of_float_s (Eio.Time.now clock) with
      | Some now when not (is_good ~now) ->
        Result.fold (renew t names directory ~now) ~ok:(fun () -> None) ~error:Option.some
      | Some _ | None -> None
    in
    (* What keeps it from being made anew today does so in a minute, too. *)
    if problem <> last then Option.iter on_problem problem;
    go ~last:problem ~told
  in
  go ~last:None ~told:None

let watch t ~clock ~on_problem =
  match t.source with
  | Loaded (files, seen) -> watch_files t files ~seen ~clock ~on_problem
  | Generated { names; directory } -> watch_end t names directory ~clock ~on_problem
