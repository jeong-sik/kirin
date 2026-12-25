(** Writes a response on an HTTP/1.x connection. See the interface. *)

type framing =
  | No_content
  | Sized of int
  | Chunked
  | Until_close

(* RFC 9110 §6.4.1: the request method and the status decide whether a
   response has content, not the handler. *)
let status_has_content status =
  let code = Http.Status.to_int status in
  code >= 200
  && code <> Http.Status.to_int `No_content
  && code <> Http.Status.to_int `Not_modified

let switches_protocols status =
  Http.Status.to_int status = Http.Status.to_int `Switching_protocols

let is_head : Http.Method.t -> bool = function
  | `HEAD -> true
  | `GET | `POST | `PUT | `DELETE | `PATCH | `OPTIONS | `TRACE | `CONNECT | `Other _ -> false

let framing ~meth ~version resp =
  if is_head meth || not (status_has_content (Response.status resp)) then No_content
  else
    match Response.body resp, (version : Http.Version.t) with
    | Response.String s, _ -> Sized (String.length s)
    | Response.Stream { length = Some n; write = _ }, _ -> Sized n
    | Response.Stream { length = None; write = _ }, `HTTP_1_1 -> Chunked
    | Response.Stream { length = None; write = _ }, (`HTTP_1_0 | `Other _) -> Until_close

let runs_writer framing resp =
  match framing, Response.body resp with
  | (Sized _ | Chunked | Until_close), Response.Stream _ -> true
  | No_content, Response.Stream _ -> false
  | (No_content | Sized _ | Chunked | Until_close), Response.String _ -> false

let content_length = "content-length"
let transfer_encoding = "transfer-encoding"
let connection = "connection"

let asks_to_close resp =
  Http.Header.get_multi (Response.headers resp) connection
  |> List.concat_map (String.split_on_char ',')
  |> List.exists (fun option -> String.lowercase_ascii (String.trim option) = "close")

let is_length s = s <> "" && String.for_all (fun c -> c >= '0' && c <= '9') s

(* The length a HEAD response may announce is the one GET would have sent
   (RFC 9110 §8.6). An empty body says nothing about it: the route may exist
   for HEAD alone and know the length without having the body. Then the
   handler's own value stands, and without one no length is sent. *)
let head_response_length resp =
  match Response.body resp with
  | Response.String "" ->
    Option.bind (Response.header content_length resp) (fun s ->
      if is_length s then Some s else None)
  | Response.String s -> Some (string_of_int (String.length s))
  | Response.Stream { length; write = _ } -> Option.map string_of_int length

let head ~meth ~version ~closes framing resp =
  let status = Response.status resp in
  let headers = Response.headers resp in
  let own = List.fold_left Http.Header.remove headers [ content_length; transfer_encoding ] in
  let framed =
    match framing with
    | Sized n -> Http.Header.add own content_length (string_of_int n)
    | Chunked -> Http.Header.add own transfer_encoding "chunked"
    | Until_close -> own
    | No_content -> (
        match head_response_length resp with
        | Some length when is_head meth && status_has_content status ->
          Http.Header.add own content_length length
        | Some _ | None -> own)
  in
  let headers =
    (* The Connection field of a 101 names the upgrade. *)
    if switches_protocols status then framed
    else
      match closes, (version : Http.Version.t) with
      | true, _ -> Http.Header.replace framed connection "close"
      (* HTTP/1.1 connections stay open unless told otherwise; an HTTP/1.0
         client that asked for keep-alive has to be told (RFC 9112 §9.3). *)
      | false, `HTTP_1_1 -> Http.Header.remove framed connection
      | false, (`HTTP_1_0 | `Other _) -> Http.Header.replace framed connection "keep-alive"
  in
  { Http.Response.version = `HTTP_1_1; status; headers }

exception Length_mismatch of { declared : int; written : int }

let () =
  Printexc.register_printer (function
    | Length_mismatch { declared; written } ->
      Some (Printf.sprintf "the body has %d bytes but declares a length of %d" written declared)
    | _ -> None)

let slice_bytes = 64 * 1024

(* Hands [s] to the connection in slices, and waits for the client after each:
   a large body is not copied into the connection's buffer at once. [frame]
   writes one slice with what goes around it. *)
let put_slices ~flush oc frame s =
  let total = String.length s in
  let rec slice off =
    let len = min slice_bytes (total - off) in
    frame ~off ~len;
    flush oc;
    if off + len < total then slice (off + len)
  in
  slice 0

let put ~flush oc s =
  put_slices ~flush oc (fun ~off ~len -> Eio.Buf_write.string oc ~off ~len s) s

(* A chunk of size zero would end the body, so for an empty string this only
   sends what is waiting. *)
let put_chunked ~flush oc s =
  put_slices ~flush oc
    (fun ~off ~len ->
      if len > 0 then begin
        Eio.Buf_write.string oc (Printf.sprintf "%x\r\n" len);
        Eio.Buf_write.string oc ~off ~len s;
        Eio.Buf_write.string oc "\r\n"
      end)
    s

let last_chunk = "0\r\n\r\n"

exception Send_interrupted

let () =
  Printexc.register_printer (function
    | Send_interrupted -> Some "a send was cancelled before the client had all of its chunk"
    | _ -> None)

(* Runs the writer of a streamed body, with [put] as its [send].

   Several fibers of the writer may send, such as one for events and one for
   heartbeats. [put] waits for the client between slices, so without the lock
   the bytes of one [send] could land inside another's.

   A [put] that raises may have sent a part of its chunk, and whatever comes
   next would land inside that chunk. So the first failure is final: every
   later [send] raises it, and so does the end of the body, also when the
   writer has caught it. A timeout around [send] is the common case.

   A fiber may outlive the writer and still hold [send]. Its bytes would land
   inside the next response, so [send] is refused once the body has ended. *)
let run_writer write put =
  let lock = Eio.Mutex.create () in
  let failure = ref None and ended = ref false in
  let check_whole () = Option.iter raise !failure in
  let send chunk =
    Eio.Mutex.use_ro lock (fun () ->
      if !ended then invalid_arg "Response body: send called after the body ended";
      check_whole ();
      try put chunk
      with exn ->
        failure :=
          Some
            (match exn with
             (* Only the fiber that was cancelled may raise [Cancelled]. *)
             | Eio.Cancel.Cancelled _ -> Send_interrupted
             | exn -> exn);
        raise exn)
  in
  Fun.protect ~finally:(fun () -> ended := true) (fun () -> write send);
  (* A fiber that outlives the writer may still be inside its [send]. *)
  Eio.Mutex.use_ro lock check_whole

let write_body ~flush oc framing resp =
  match framing, Response.body resp with
  | No_content, (Response.String _ | Response.Stream _) -> flush oc
  | (Sized _ | Chunked | Until_close), Response.String s -> put ~flush oc s
  | Sized declared, Response.Stream { write; length = _ } ->
    let written = ref 0 in
    run_writer write (fun chunk ->
      written := !written + String.length chunk;
      if !written > declared then raise (Length_mismatch { declared; written = !written });
      put ~flush oc chunk);
    if !written <> declared then raise (Length_mismatch { declared; written = !written });
    flush oc
  | Until_close, Response.Stream { write; length = _ } ->
    run_writer write (put ~flush oc);
    flush oc
  | Chunked, Response.Stream { write; length = _ } ->
    run_writer write (put_chunked ~flush oc);
    Eio.Buf_write.string oc last_chunk;
    flush oc
