type sending = { text : string; mutable times : int }

(* The lock is for all of the table, and held only while somebody looks something up there. *)
type t = {
  lock : Mutex.t;
  sending : (int * int64, sending list) Hashtbl.t;
  bytes : int Atomic.t;
}

let create () = { lock = Mutex.create (); sending = Hashtbl.create 64; bytes = Atomic.make 0 }
let bytes t = Atomic.get t.bytes
let count t n = ignore (Atomic.fetch_and_add t.bytes n : int)
let least = 4 * 1024

(* Texts are the same when they have the same address, whatever is in them. The garbage
   collector may change that, so it is no key. The length is one, together with eight bytes
   from the middle: the pieces of files that are on their way all have the same length. *)
let key text =
  let length = String.length text in
  (length, String.get_int64_ne text (length / 2))

let with_key t key = Option.value (Hashtbl.find_opt t.sending key) ~default:[]

let add t text =
  let key = key text in
  let others = with_key t key in
  match List.find_opt (fun one -> one.text == text) others with
  | Some one ->
    one.times <- one.times + 1;
    one
  | None ->
    let one = { text; times = 1 } in
    Hashtbl.replace t.sending key (one :: others);
    count t (String.length text);
    one

let remove t one =
  one.times <- one.times - 1;
  if one.times = 0 then begin
    let key = key one.text in
    count t (-String.length one.text);
    match List.filter (fun other -> other != one) (with_key t key) with
    | [] -> Hashtbl.remove t.sending key
    | others -> Hashtbl.replace t.sending key others
  end

let during t texts fn =
  match List.filter (fun text -> String.length text >= least) texts with
  | [] -> fn ()
  | texts ->
    let sending = Mutex.protect t.lock (fun () -> List.map (add t) texts) in
    Fun.protect fn ~finally:(fun () ->
      Mutex.protect t.lock (fun () -> List.iter (remove t) sending))
