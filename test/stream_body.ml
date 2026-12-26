(* A body that is made while it is sent, as the server sees it. *)

(* The function that gives the body of [response] to a [send], block by block. *)
let writer response =
  match Kirin.Response.body response with
  | String _ | Upgrade _ | Problem _ -> Alcotest.fail "the body is not made while it is sent"
  | Stream { write; length = _ } ->
    let stopping, _ = Eio.Promise.create () in
    fun send -> write { send; stopping; timers = None }

let blocks response =
  let sent = ref [] in
  writer response (fun block -> sent := block :: !sent);
  List.rev !sent

(* What a client has got when the body of [response] fails. [send] runs after each block. *)
let sent_before_failure ?(send = ignore) response =
  let write = writer response and sent = Buffer.create 100 in
  let send_and_keep block =
    Buffer.add_string sent block;
    send block
  in
  match write send_and_keep with
  | () -> Alcotest.failf "the body did not fail, but sent %d bytes" (Buffer.length sent)
  | exception _ -> Buffer.contents sent
