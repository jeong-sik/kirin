(* The buffers of one size. *)
type kind = {
  size : int;
  spare : Cstruct.t Stack.t;  (* the ones that nobody uses now *)
}

type t = {
  smaller : kind list;  (* the smallest first *)
  largest : kind;
}

let kind size = { size; spare = Stack.create () }

(* Enough for the head of a response and a short text. *)
let smallest = 4096

(* Each size is so many times the one before. *)
let step = 4

let create ~size =
  let rec sizes_from next =
    if next * step > size then [] else next :: sizes_from (next * step)
  in
  { smaller = List.map kind (sizes_from smallest); largest = kind size }

(* With many slow clients there are many buffers at a time. They are not all kept, only so
   many bytes of each size.

   To make a buffer costs more than it seems: the garbage collector counts it, and works
   more often. *)
let max_spare = 1024 * 1024

let lend t ~room fn =
  let { size; spare } =
    Option.value (List.find_opt (fun { size; _ } -> room <= size) t.smaller) ~default:t.largest
  in
  let buffer =
    match Stack.pop_opt spare with
    | Some buffer -> buffer
    | None -> Cstruct.create_unsafe size
  in
  Fun.protect
    (fun () -> fn buffer)
    ~finally:(fun () -> if Stack.length spare * size < max_spare then Stack.push buffer spare)
