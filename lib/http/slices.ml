type t = {
  size : int;
  spare : Cstruct.t Stack.t;  (* the ones that nobody uses now *)
}

let create ~size = { size; spare = Stack.create () }

(* With many slow clients there are many buffers at a time. They are not all
   kept. *)
let max_spare = 16

let lend t fn =
  let buffer =
    match Stack.pop_opt t.spare with
    | Some buffer -> buffer
    | None -> Cstruct.create_unsafe t.size
  in
  Fun.protect
    (fun () -> fn buffer)
    ~finally:(fun () -> if Stack.length t.spare < max_spare then Stack.push buffer t.spare)
