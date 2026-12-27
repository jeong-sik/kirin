(* Texts are the same when they have the same address, whatever is in them. The garbage
   collector may change it, so it is no key, but the length is one. *)
type sending = { text : string; mutable times : int }
type t = { load : Load.t; by_length : (int, sending list) Hashtbl.t }

let create load = { load; by_length = Hashtbl.create 16 }
let least = 4 * 1024

let with_length t length = Option.value (Hashtbl.find_opt t.by_length length) ~default:[]

let add t text =
  let length = String.length text in
  let others = with_length t length in
  match List.find_opt (fun one -> one.text == text) others with
  | Some one ->
    one.times <- one.times + 1;
    one
  | None ->
    let one = { text; times = 1 } in
    Hashtbl.replace t.by_length length (one :: others);
    Load.add_unsent t.load length;
    one

let remove t one =
  one.times <- one.times - 1;
  if one.times = 0 then begin
    let length = String.length one.text in
    Load.add_unsent t.load (-length);
    match List.filter (fun other -> other != one) (with_length t length) with
    | [] -> Hashtbl.remove t.by_length length
    | others -> Hashtbl.replace t.by_length length others
  end

let during t texts fn =
  match List.filter (fun text -> String.length text >= least) texts with
  | [] -> fn ()
  | texts ->
    let sending = List.map (add t) texts in
    Fun.protect fn ~finally:(fun () -> List.iter (remove t) sending)
