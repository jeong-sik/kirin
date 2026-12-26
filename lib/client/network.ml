type flow = Eio.Flow.two_way_ty Eio.Resource.t

type t = {
  look_up : string -> Eio.Net.Ipaddr.v4v6 list;
  connect : sw:Eio.Switch.t -> Eio.Net.Ipaddr.v4v6 -> int -> flow;
}

(* Some versions of Eio have an exception for a name without an address, the others
   return []. *)
let look_up net name =
  match Eio.Net.getaddrinfo_stream net name with
  | addresses ->
    List.filter_map (function `Tcp (address, _) -> Some address | `Unix _ -> None) addresses
  | exception Eio.Io _ -> []

(* A long request goes out in several writes. Without this the operating system would
   hold back the last one until the server has acknowledged the ones before. *)
let send_at_once socket =
  let set descriptor =
    (* The server may have closed the connection already. Whoever uses it will see. *)
    try Unix.setsockopt descriptor TCP_NODELAY true with Unix.Unix_error _ -> ()
  in
  Option.iter
    (fun fd -> Eio_unix.Fd.use fd set ~if_closed:ignore)
    (Eio_unix.Resource.fd_opt socket)

let connect net ~sw address port =
  let socket = Eio.Net.connect ~sw net (`Tcp (address, port)) in
  send_at_once socket;
  (socket :> flow)

let system net = { look_up = look_up net; connect = (fun ~sw -> connect net ~sw) }
