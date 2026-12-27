(* A body that is made while it is sent, as the server sees it. *)

(* The function that gives the body of [response] to a [send], block by block. *)
let writer ?(await_turn = ignore) response =
  match Kirin.Response.body response with
  | String _ | Upgrade _ | Problem _ -> Alcotest.fail "the body is not made while it is sent"
  | Stream { write; length = _ } ->
    let stopping, _ = Eio.Promise.create () in
    fun send -> write { send; await_turn; stopping; timers = None }

let blocks response =
  let sent = ref [] in
  writer response (fun block -> sent := block :: !sent);
  List.rev !sent

(* The same of a body that is somewhere else until it is sent, such as a file. Each block has
   to wait for its turn. *)
let blocks_in_turns response =
  let sent = ref [] and is_its_turn = ref false in
  writer response
    ~await_turn:(fun () -> is_its_turn := true)
    (fun block ->
      if not !is_its_turn then Alcotest.fail "a block has not waited for its turn";
      is_its_turn := false;
      sent := block :: !sent);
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
