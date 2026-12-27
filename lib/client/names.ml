type answer = (Eio.Net.Ipaddr.v4v6 list, exn * Printexc.raw_backtrace) result

type question = {
  name : string;
  answer : answer Eio.Promise.t;
  set_answer : answer Eio.Promise.u;
  mutable asking : int;  (* fibers that wait for the answer *)
}

type t = {
  fibers : Fibers.t;
  network : Network.t;
  open_questions : (string, question) Hashtbl.t;
}

let create fibers network = { fibers; network; open_questions = Hashtbl.create 16 }

(* When the system has no thread to give, Eio ends the whole event loop. A name server that
   answers has enough with these: each name is a matter of milliseconds. *)
let most_at_once = 64
let places = Eio.Semaphore.make most_at_once

let ask t question =
  let answer =
    match t.network.look_up question.name with
    | addresses -> Ok addresses
    | exception exn -> Error (exn, Printexc.get_raw_backtrace ())
  in
  Eio.Promise.resolve question.set_answer answer

(* A fiber of the client, because those who ask may leave. *)
let start t question =
  Fibers.start t.fibers (fun () ->
    Eio.Semaphore.acquire places;
    Fun.protect
      (fun () -> if question.asking > 0 then ask t question)
      ~finally:(fun () -> Eio.Semaphore.release places);
    (* No other fiber has run since the last look at [asking], or since the answer. *)
    Hashtbl.remove t.open_questions question.name)

let question t name =
  match Hashtbl.find_opt t.open_questions name with
  | Some question -> question
  | None ->
    let answer, set_answer = Eio.Promise.create () in
    let question = { name; answer; set_answer; asking = 0 } in
    Hashtbl.add t.open_questions name question;
    start t question;
    question

let look_up t name =
  let question = question t name in
  question.asking <- question.asking + 1;
  match
    Fun.protect
      (fun () -> Eio.Promise.await question.answer)
      ~finally:(fun () -> question.asking <- question.asking - 1)
  with
  | Ok addresses -> addresses
  | Error (exn, backtrace) -> Printexc.raise_with_backtrace exn backtrace
