type progress = Coming | Finished | Cut

type t = {
  length : int option;  (* what the request has announced *)
  give : int -> unit;
  largest_window : int;
  mutable window : int;  (* what the client may have on the way and unread here *)
  mutable open_for : int;  (* what is left of it *)
  mutable to_give : int;  (* what the client could have back *)
  mutable received : int;
  mutable progress : progress;
  (* What nobody has read is [unread] bytes of [buffer] from [start]. The frames are put
     together: a frame of its own for each byte must not cost more than the byte. *)
  mutable buffer : Cstruct.t;
  mutable start : int;
  mutable unread : int;
  mutable on_news : unit Eio.Promise.u option;  (* wakes the fiber that reads *)
}

let create ~length ~window ~give =
  {
    length;
    give;
    largest_window = max window Frame.default_window;
    window = Frame.default_window;
    open_for = Frame.default_window;
    to_give = 0;
    received = 0;
    progress = Coming;
    buffer = Cstruct.empty;
    start = 0;
    unread = 0;
    on_news = None;
  }

let is_finished t = t.progress = Finished
let received t = t.received

(* A request may announce how long it is, and end its stream some time after that. *)
let has_all t = t.progress = Finished || t.length = Some t.received
let is_empty_for_now t = t.unread = 0 && t.progress = Coming && not (has_all t)

let tell t =
  Option.iter (fun on_news -> Eio.Promise.resolve on_news ()) t.on_news;
  t.on_news <- None

let rec await t =
  if is_empty_for_now t then begin
    let news, on_news = Eio.Promise.create () in
    t.on_news <- Some on_news;
    Eio.Promise.await news;
    await t
  end

(* The window *)

(* A frame for every few bytes would be more than they are worth. *)
let give_back t n =
  t.to_give <- t.to_give + n;
  if t.progress = Coming && t.to_give >= t.window / 2 then begin
    t.open_for <- t.open_for + t.to_give;
    t.give t.to_give;
    t.to_give <- 0
  end

let widen t =
  let is_enough = match t.length with Some length -> length <= t.window | None -> false in
  if t.progress = Coming && t.window < t.largest_window && not is_enough then begin
    let more = t.largest_window - t.window in
    t.window <- t.largest_window;
    t.open_for <- t.open_for + more;
    t.give more
  end

(* What arrives *)

let error code why = Error { Frame.whole_connection = false; code; why }

let keep t data =
  let n = Cstruct.length data and capacity = Cstruct.length t.buffer in
  let needed = t.unread + n in
  if t.start + needed > capacity then begin
    let buffer =
      if needed <= capacity then t.buffer
      else Cstruct.create_unsafe (min t.largest_window (max needed (2 * capacity)))
    in
    Cstruct.blit t.buffer t.start buffer 0 t.unread;
    t.buffer <- buffer;
    t.start <- 0
  end;
  Cstruct.blit data 0 t.buffer (t.start + t.unread) n;
  t.unread <- needed

let add t ~size data =
  let n = Cstruct.length data in
  if size > t.open_for then error Flow_control_error "more data than the window lets"
  else begin
    t.open_for <- t.open_for - size;
    t.received <- t.received + n;
    match t.length with
    | Some length when t.received > length ->
      error Protocol_error "more data than the request has announced"
    | Some _ | None ->
      if n > 0 then begin
        keep t data;
        tell t
      end;
      give_back t (size - n);
      Ok ()
  end

let ends_as t progress =
  if t.progress = Coming then t.progress <- progress;
  tell t

let finish t =
  match t.length with
  | Some length when t.received < length ->
    error Protocol_error "less data than the request has announced"
  | Some _ | None -> Ok (ends_as t Finished)

let cut t = ends_as t Cut

(* Reading *)

let view t ~ensure ~limit =
  let check length = if length > limit then raise (Body.Failed (Too_large { limit })) in
  Option.iter check t.length;
  widen t;
  if is_empty_for_now t then ensure ();
  check t.received;
  if t.unread = 0 && not (has_all t) then raise (Body.Failed Cut_short);
  Cstruct.sub t.buffer t.start t.unread

let consume t n =
  t.start <- t.start + n;
  t.unread <- t.unread - n;
  give_back t n

let body t ~ensure ~limit =
  Body.read_by { view = view t ~ensure; consume = consume t } ~length:t.length ~limit
