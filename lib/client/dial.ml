(* RFC 8305 §8 recommends this. *)
let seconds_before_the_next = 0.25

let is_v4 address = Eio.Net.Ipaddr.fold address ~v4:(fun _ -> true) ~v6:(fun _ -> false)

(* One of each family in turn, beginning with the family of the first address: when a
   whole family does not work, the second address does (RFC 8305 §4). *)
let alternate = function
  | [] -> []
  | first :: _ as addresses ->
    let same, other = List.partition (fun a -> is_v4 a = is_v4 first) addresses in
    let rec merge a b =
      match a, b with
      | [], rest | rest, [] -> rest
      | a :: more_a, b :: more_b -> a :: b :: merge more_a more_b
    in
    merge same other

let addresses (network : Network.t) ~allow (host : Url.host) =
  let found =
    match host with
    | Address address -> [ address ]
    | Name name -> network.look_up name
  in
  let allow a = (match host with Address _ -> true | Name _ -> false) || allow a in
  match found, List.filter allow found with
  | [], _ -> Error Error.Unknown_host
  | _ :: _, [] -> Error Error.Forbidden_address
  | _ :: _, allowed -> Ok (alternate allowed)

type attempt =
  | Connected of Network.flow
  | Too_late  (* another one was faster, or nobody waits any more *)

(* Tries one address. The switch closes the connection, also one that is only half
   open when it is too late. *)
let attempt (network : Network.t) ~over ~port address use =
  Eio.Switch.run ~name:"connection" @@ fun sw ->
  match
    Eio.Fiber.first
      (fun () -> Connected (network.connect ~sw address port))
      (fun () ->
        ignore (Eio.Promise.await over);
        Too_late)
  with
  | Connected flow -> Ok (use flow)
  | Too_late -> Ok ()
  | exception (Eio.Cancel.Cancelled _ as exn) -> raise exn
  | exception exn -> Error (Error.Cannot_connect exn)

let connect network ~clock ~allow ~over (url : Url.t) use =
  let result = ref (Ok ()) in
  let addresses_in_time () =
    Eio.Fiber.first
      (fun () -> addresses network ~allow url.host)
      (fun () ->
        ignore (Eio.Promise.await over);
        Ok [])
  in
  let rec try_each = function
    | [] -> ()
    | _ :: _ when Eio.Promise.is_resolved over -> ()
    | address :: others ->
      let ended, set_ended = Eio.Promise.create () in
      Eio.Fiber.both
        (fun () ->
          result := attempt network ~over ~port:url.port address use;
          Eio.Promise.resolve set_ended ())
        (fun () ->
          if others <> [] then begin
            Eio.Fiber.first
              (fun () -> Eio.Promise.await ended)
              (fun () -> Eio.Time.Mono.sleep clock seconds_before_the_next);
            try_each others
          end)
  in
  match addresses_in_time () with
  | Error reason -> Error reason
  | Ok addresses ->
    try_each addresses;
    !result
