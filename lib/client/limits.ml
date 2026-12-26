type t = { connect : float; silence : float; whole : float; body_size : int }

let mebibyte = 1024 * 1024
let default = { connect = 10.; silence = 60.; whole = 60.; body_size = 10 * mebibyte }

type time = Connect | Silence | Whole
