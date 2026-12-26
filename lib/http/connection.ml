type flow = Eio.Flow.two_way_ty Eio.Resource.t

type shared = {
  transports : Transport.shared;
  agree : (flow -> (Secure.agreed, Secure.failure) result) option;
  http2 : bool;
}

(* Their names in a handshake (RFC 7301 §6, RFC 9113 §3.1). *)
let http1_protocol = "http/1.1"
let http2_protocol = "h2"

let share ~sw ~limits ~leaving ~clock ~mono_clock ?secure ~http2 for_request =
  let protocols = if http2 then [ http2_protocol; http1_protocol ] else [ http1_protocol ] in
  {
    transports = Transport.share ~sw ~limits ~leaving ~clock ~mono_clock for_request;
    agree = Option.map (fun (secure : Secure.t) -> secure.agree ~protocols) secure;
    http2;
  }

let finish { transports; _ } = Transport.finish transports

(* Without TLS *)

(* No request of HTTP/1.1 begins like that, but one with POST or PUT needs a second byte to
   show it. *)
let begins_with_http2 { Transport.shared = { timers; limits; _ }; input; _ } =
  match Timers.within timers limits.head (fun _ -> Http2.is_preface input) with
  | Ok is_http2 -> is_http2
  | Error `Timeout | (exception End_of_file) -> false

let serve_in_the_open transport ~http2 ~reset =
  if not http2 then Http1.serve transport ~reset
  else if Transport.await_first_byte transport ~is_first:true then
    if begins_with_http2 transport then Http2.serve transport
    else Http1.serve transport ~reset

(* With TLS *)

(* A client that opens a connection for TLS speaks first and at once. So this is not the time
   to wait for a request, which is much longer. *)
let agree_in_time transports agree flow =
  let { Transport.timers; limits; _ } = transports in
  match
    Timers.within timers limits.head (fun limit ->
      Transport.told_to_stop transports
        (fun () -> Timers.set limit limits.close)
        (fun () -> agree flow))
  with
  | Ok result -> result
  | Error `Timeout -> Error Secure.Too_slow
  | exception Eio.Io _ -> Error Secure.Ended

(* This is mostly a browser that was given http:// with the port of https://. *)
let ask_for_tls (transport : Transport.t) =
  let text = "This port speaks HTTPS, and this was HTTP without TLS.\n" in
  let response =
    {
      Response.status = `Bad_request;
      headers = Http.Header.of_list [ "content-type", "text/plain; charset=utf-8" ];
      body = String text;
    }
  in
  let head =
    let meth = `GET and version = `HTTP_1_1 in
    let framing = Response.framing version (Response.content ~meth response) in
    let date = Date.now transport.shared.date in
    Response.head ~meth ~version ~closes:true ~date framing response
  in
  match Output.send transport.output [ head; text ] with
  | () -> Transport.linger transport
  | exception Output.Failed _ -> ()

(* RFC 8446 §6.1. A client that takes nothing any more does not hear it either. *)
let say_goodbye { Transport.shared = { timers; limits; _ }; flow; output; _ } =
  if Option.is_none (Output.failure output) then
    match Timers.within timers limits.close (fun _ -> Eio.Flow.shutdown flow `Send) with
    | Ok () | Error `Timeout | (exception Eio.Io _) -> ()

let serve_agreed transport ~protocol ~reset =
  (* A goodbye would say that this response is complete. *)
  let is_cut = ref false in
  let reset () =
    is_cut := true;
    reset ()
  in
  if protocol = Some http2_protocol then Http2.serve transport
  else Http1.serve transport ~reset;
  if not !is_cut then say_goodbye transport

let serve { transports; agree; http2 } ~peer ~reset flow =
  let flow = (flow :> flow) in
  let on flow ~is_secure fn =
    Eio.Switch.run ~name:"connection" @@ fun sw ->
    fn (Transport.create transports ~sw ~peer ~is_secure flow)
  in
  match agree with
  | None -> Ok (on flow ~is_secure:false (serve_in_the_open ~http2 ~reset))
  | Some agree -> (
    match agree_in_time transports agree flow with
    | Ok { flow; protocol } -> Ok (on flow ~is_secure:true (serve_agreed ~protocol ~reset))
    | Error Not_secure as failed ->
      on flow ~is_secure:false ask_for_tls;
      failed
    | Error (Ended | Too_slow | Refused _) as failed -> failed)
