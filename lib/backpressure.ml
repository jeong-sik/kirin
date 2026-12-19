(** Kirin Backpressure Module

    Flow control for streaming data between producers and consumers.
    Prevents fast producers from overwhelming slow consumers.

    {b Features:}
    - Bounded buffers with configurable capacity
    - Async channels for producer-consumer patterns
    - Rate limiting for controlled throughput
    - Windowed flow control

    {b Example - Bounded Channel:}
    {[
      let ch = Backpressure.Channel.create ~capacity:100 () in

      (* Producer - blocks when buffer full *)
      Backpressure.Channel.send ch "data";

      (* Consumer - blocks when buffer empty *)
      let data = Backpressure.Channel.recv ch in
    ]}

    {b Example - Rate Limited Stream:}
    {[
      let limiter = Backpressure.RateLimiter.create ~rate:1000.0 () in

      Stream.response (fun yield ->
        for i = 1 to 10000 do
          Backpressure.RateLimiter.acquire limiter;
          yield (Printf.sprintf "Item %d\n" i)
        done)
    ]}
*)

(** {1 Types} *)

(** Backpressure strategy *)
type strategy =
  | Block        (** Block producer until consumer catches up *)
  | Drop_oldest  (** Drop oldest items when buffer full *)
  | Drop_newest  (** Drop newest items when buffer full *)
  | Error        (** Raise exception when buffer full *)

(** Buffer overflow error *)
exception Buffer_overflow

(** Channel closed error *)
exception Channel_closed

(** {1 Bounded Buffer} *)

module Buffer = struct
  (** Bounded buffer with backpressure *)
  type 'a t = {
    mutable items : 'a list;
    mutable size : int;
    capacity : int;
    strategy : strategy;
    mutex : Eio.Mutex.t;
    not_full : Eio.Condition.t;
    not_empty : Eio.Condition.t;
  }

  (** Create a bounded buffer. [capacity] must be positive: with
      [capacity <= 0] the buffer is always full and a [Block] push never
      returns. *)
  let create ?(capacity = 1000) ?(strategy = Block) () =
    if capacity <= 0 then
      invalid_arg
        (Printf.sprintf
           "Backpressure.Buffer.create: capacity must be > 0 (got %d)"
           capacity);
    {
      items = [];
      size = 0;
      capacity;
      strategy;
      mutex = Eio.Mutex.create ();
      not_full = Eio.Condition.create ();
      not_empty = Eio.Condition.create ();
    }

  (** Check if buffer is full *)
  let is_full t = t.size >= t.capacity

  (** Check if buffer is empty *)
  let is_empty t = t.size = 0

  (** Current buffer size *)
  let length t = t.size

  (* Locking: functions that wait on a condition run under
     [Eio.Mutex.use_ro], following the Eio [Condition] docs. The wait stays
     cancellable, and an exception (cancellation) unlocks the mutex instead
     of poisoning it. Every mutation happens after the last point that can
     raise, so the protected state is consistent whenever the mutex is
     released. *)

  (* Caller holds [t.mutex]. *)
  let enqueue_locked t item =
    t.items <- item :: t.items;
    t.size <- t.size + 1;
    Eio.Condition.broadcast t.not_empty

  (* Caller holds [t.mutex]. Removes and returns the oldest item. *)
  let take_oldest_locked t =
    match List.rev t.items with
    | [] -> None
    | item :: rest ->
      t.items <- List.rev rest;
      t.size <- t.size - 1;
      Eio.Condition.broadcast t.not_full;
      Some item

  (** Push item to buffer (may block or drop based on strategy). *)
  let push t item =
    let overflowed =
      Eio.Mutex.use_ro t.mutex (fun () ->
        match t.strategy with
        | Block ->
          while is_full t do
            Eio.Condition.await t.not_full t.mutex
          done;
          enqueue_locked t item;
          false
        | Drop_oldest ->
          (* capacity > 0, so a full buffer has an item to drop. *)
          if is_full t then ignore (take_oldest_locked t);
          enqueue_locked t item;
          false
        | Drop_newest ->
          if not (is_full t) then enqueue_locked t item;
          false
        | Error ->
          if is_full t then true
          else begin
            enqueue_locked t item;
            false
          end)
    in
    (* Raised after the mutex is released: raising inside [use_rw] would
       poison the mutex and break every later push and pop. *)
    if overflowed then raise Buffer_overflow

  (** Pop item from buffer (blocks if empty) *)
  let pop t =
    Eio.Mutex.use_ro t.mutex (fun () ->
      let rec take () =
        match take_oldest_locked t with
        | Some item -> item
        | None ->
          Eio.Condition.await t.not_empty t.mutex;
          take ()
      in
      take ())

  (** Try to pop without blocking *)
  let try_pop t =
    Eio.Mutex.use_rw ~protect:true t.mutex (fun () -> take_oldest_locked t)

  (** Clear all items *)
  let clear t =
    Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
      t.items <- [];
      t.size <- 0;
      Eio.Condition.broadcast t.not_full
    )
end

(** {1 Async Channel} *)

module Channel = struct
  (** Async channel for producer-consumer patterns. [closed] is guarded by
      [buffer.mutex], the mutex [recv] waits on, so [close] cannot slip
      between a receiver's check of [closed] and its wait. *)
  type 'a t = {
    buffer : 'a Buffer.t;
    mutable closed : bool;
  }

  (** Create a channel with bounded capacity *)
  let create ?(capacity = 1000) ?(strategy = Block) () = {
    buffer = Buffer.create ~capacity ~strategy ();
    closed = false;
  }

  (** Check if channel is closed *)
  let is_closed t =
    Eio.Mutex.use_ro t.buffer.Buffer.mutex (fun () -> t.closed)

  (** Send a value (may block based on strategy) *)
  let send t value =
    if is_closed t then raise Channel_closed;
    Buffer.push t.buffer value

  (** Receive a value (blocks if empty). Buffered values are still
      delivered after [close]; once the channel is closed and empty,
      raises [Channel_closed]. *)
  let recv t =
    let b = t.buffer in
    let received =
      Eio.Mutex.use_ro b.Buffer.mutex (fun () ->
        let rec take () =
          match Buffer.take_oldest_locked b with
          | Some _ as item -> item
          | None when t.closed -> None
          | None ->
            Eio.Condition.await b.Buffer.not_empty b.Buffer.mutex;
            take ()
        in
        take ())
    in
    match received with
    | Some value -> value
    | None -> raise Channel_closed

  (** Try to receive without blocking. [None] when empty, open or closed. *)
  let try_recv t = Buffer.try_pop t.buffer

  (** Close the channel and wake receivers blocked on an empty channel. *)
  let close t =
    let b = t.buffer in
    Eio.Mutex.use_rw ~protect:true b.Buffer.mutex (fun () ->
      t.closed <- true;
      Eio.Condition.broadcast b.Buffer.not_empty)

  (** Number of items in channel *)
  let length t = Buffer.length t.buffer

  (** Iterate over channel until closed *)
  let iter f t =
    try
      while true do
        let value = recv t in
        f value
      done
    with Channel_closed -> ()

  (** Convert channel to a Seq *)
  let to_seq t =
    let rec next () =
      match try_recv t with
      | Some v -> Seq.Cons (v, next)
      | None ->
        if is_closed t then Seq.Nil
        else begin
          (* Small delay before retry *)
          Time_compat.sleep 0.001;
          next ()
        end
    in
    next
end

(** {1 Rate Limiter} *)

module RateLimiter = struct
  (** Token bucket rate limiter *)
  type t = {
    rate : float;           (** Tokens per second *)
    burst : int;            (** Maximum burst size *)
    mutable tokens : float;
    mutable last_update : float;
    mutex : Eio.Mutex.t;
  }

  (** Create a rate limiter *)
  let create ?(rate = 100.0) ?(burst = 10) () = {
    rate;
    burst;
    tokens = float_of_int burst;
    last_update = Time_compat.now ();
    mutex = Eio.Mutex.create ();
  }

  (** Refill tokens based on elapsed time *)
  let refill t =
    let now = Time_compat.now () in
    let elapsed = now -. t.last_update in
    let new_tokens = t.tokens +. (elapsed *. t.rate) in
    t.tokens <- min (float_of_int t.burst) new_tokens;
    t.last_update <- now

  (** Acquire a token (blocks if none available) *)
  let acquire t =
    let rec loop () =
      let should_wait = Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
        refill t;
        if t.tokens >= 1.0 then begin
          t.tokens <- t.tokens -. 1.0;
          None
        end else
          let wait_time = (1.0 -. t.tokens) /. t.rate in
          Some (min wait_time 0.1)
      ) in
      match should_wait with
      | None -> ()
      | Some delay ->
        Time_compat.sleep delay;
        loop ()
    in
    loop ()

  (** Try to acquire a token without blocking *)
  let try_acquire t =
    Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
      refill t;
      if t.tokens >= 1.0 then begin
        t.tokens <- t.tokens -. 1.0;
        true
      end else
        false
    )

  (** Acquire multiple tokens *)
  let acquire_n t n =
    for _ = 1 to n do
      acquire t
    done

  (** Get current token count *)
  let available t =
    Eio.Mutex.use_ro t.mutex (fun () ->
      refill t;
      int_of_float t.tokens
    )
end

(** {1 Windowed Flow Control} *)

module Window = struct
  (** Sliding window for flow control *)
  type t = {
    mutable size : int;          (** Current window size *)
    max_size : int;              (** Maximum window size *)
    mutable in_flight : int;     (** Items in flight *)
    mutex : Eio.Mutex.t;
    space_available : Eio.Condition.t;
  }

  (** Create a window.

      All sizes must be strictly positive, and [initial_size <=
      max_size].  A zero or negative size makes [reserve]
      permanently block (the wait loop's condition can never
      become false through [release]), turning a misconfiguration
      into a silent fiber leak. *)
  let create ?(initial_size = 65536) ?(max_size = 1048576) () =
    if max_size <= 0 then
      invalid_arg
        (Printf.sprintf
           "Backpressure.Window.create: max_size must be > 0 (got %d)"
           max_size);
    if initial_size <= 0 then
      invalid_arg
        (Printf.sprintf
           "Backpressure.Window.create: initial_size must be > 0 (got %d)"
           initial_size);
    if initial_size > max_size then
      invalid_arg
        (Printf.sprintf
           "Backpressure.Window.create: initial_size (%d) > max_size (%d)"
           initial_size max_size);
    {
      size = initial_size;
      max_size;
      in_flight = 0;
      mutex = Eio.Mutex.create ();
      space_available = Eio.Condition.create ();
    }

  (** Reserve space in the window (blocks if full).

      Rejects two attacker-shaped (or buggy-caller) inputs that
      would otherwise corrupt the window invariant:

      - [amount <= 0]: the wait condition [in_flight + amount >
        size] is trivially false for non-positive amounts, so the
        loop falls through and [in_flight] gets decreased — the
        next caller sees a negative [in_flight] and reserves
        succeed against capacity that does not actually exist.
      - [amount > max_size]: the wait condition can never become
        false even with a full [release] + [update_size] (a
        fresh window is at [max_size] and that is still less
        than [amount]).  The fiber would block forever — a
        silent deadlock distinct from a normal "wait for
        capacity" wait because no caller action can unblock it. *)
  let reserve t amount =
    if amount <= 0 then
      invalid_arg
        (Printf.sprintf
           "Backpressure.Window.reserve: amount must be > 0 (got %d)"
           amount);
    if amount > t.max_size then
      invalid_arg
        (Printf.sprintf
           "Backpressure.Window.reserve: amount %d exceeds max_size %d (would block forever)"
           amount t.max_size);
    Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
      while t.in_flight + amount > t.size do
        Eio.Condition.await t.space_available t.mutex
      done;
      t.in_flight <- t.in_flight + amount
    )

  (** Release space in the window *)
  let release t amount =
    Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
      t.in_flight <- max 0 (t.in_flight - amount);
      Eio.Condition.broadcast t.space_available
    )

  (** Update window size (e.g., from WINDOW_UPDATE frame) *)
  let update_size t new_size =
    Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
      t.size <- min new_size t.max_size;
      Eio.Condition.broadcast t.space_available
    )

  (** Get available space *)
  let available t =
    Eio.Mutex.use_ro t.mutex (fun () ->
      max 0 (t.size - t.in_flight)
    )

  (** Get current window size *)
  let current_size t = t.size

  (** Get in-flight count *)
  let in_flight t = t.in_flight
end

(** {1 Flow Control Helpers} *)

(** Apply backpressure to a producer function *)
let with_backpressure ~buffer producer =
  fun yield ->
    producer (fun item ->
      Buffer.push buffer item;
      yield item
    )

(** Rate-limited producer *)
let with_rate_limit ~limiter producer =
  fun yield ->
    producer (fun item ->
      RateLimiter.acquire limiter;
      yield item
    )

(** Windowed producer *)
let with_window ~window ~item_size producer =
  fun yield ->
    producer (fun item ->
      Window.reserve window item_size;
      yield item;
      Window.release window item_size
    )

(** {1 Statistics} *)

type stats = {
  items_sent : int;
  items_dropped : int;
  total_wait_time : float;
  max_buffer_size : int;
}

let empty_stats = {
  items_sent = 0;
  items_dropped = 0;
  total_wait_time = 0.0;
  max_buffer_size = 0;
}
