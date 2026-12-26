(* A clock that shows what a test says. Nobody can sleep on it. *)

module Clock = struct
  type t = float ref  (* seconds *)
  type time = Mtime.t

  let now t = Mtime.of_uint64_ns (Int64.of_float (!t *. 1e9))
  let sleep_until _ _ = failwith "Hand_clock: nobody moves this clock"
end

let make seconds = Eio.Resource.T (seconds, Eio.Time.Pi.clock (module Clock))
