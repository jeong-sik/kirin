type t = {
  idle : float;
  head : float;
  head_size : int;
  body : float;
  body_rate : int;
  body_size : int;
  handler : float;
  write : float;
  unread : int;
  close : float;
}

let kibibyte = 1024

let default =
  {
    idle = 75.;
    head = 10.;
    head_size = 64 * kibibyte;
    body = 20.;
    body_rate = 500;
    body_size = 10 * kibibyte * kibibyte;
    handler = 30.;
    write = 60.;
    unread = 256 * kibibyte;
    close = 2.;
  }

let shortest_time t = List.fold_left Float.min t.idle [ t.head; t.body; t.handler; t.write; t.close ]
