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
   many bytes of each size, and of the largest ones so many that this number of clients can be
   answered at the same time.

   To make a buffer costs more than it seems: the garbage collector counts it, and works
   more often. *)
let max_spare_bytes = 1024 * 1024
let min_spare_buffers = 64

let has_room { size; spare } =
  let buffers = Stack.length spare in
  buffers < min_spare_buffers || buffers * size < max_spare_bytes

let lend t ~room fn =
  let kind =
    Option.value (List.find_opt (fun { size; _ } -> room <= size) t.smaller) ~default:t.largest
  in
  let buffer =
    match Stack.pop_opt kind.spare with
    | Some buffer -> buffer
    | None -> Cstruct.create_unsafe kind.size
  in
  Fun.protect
    (fun () -> fn buffer)
    ~finally:(fun () -> if has_room kind then Stack.push buffer kind.spare)
