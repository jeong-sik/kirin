type t = {
  bytes : int;
  fields : int;
  nesting : int;
  batch : int;
}

(* What people and their tools send has fewer than 1,000 fields: the usual question about a
   whole schema has about 100. Functions here call themselves for each level, and the stack
   of a fiber stays as large as it was once. *)
let default = { bytes = 1_000_000; fields = 5_000; nesting = 200; batch = 0 }
