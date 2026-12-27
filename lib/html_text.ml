let add_escaped out text =
  String.iter
    (function
      | '&' -> Buffer.add_string out "&amp;"
      | '<' -> Buffer.add_string out "&lt;"
      | '>' -> Buffer.add_string out "&gt;"
      | '"' -> Buffer.add_string out "&quot;"
      | '\'' -> Buffer.add_string out "&#x27;"
      (* As it is, a browser would make a line feed of it before it reads anything else. *)
      | '\r' -> Buffer.add_string out "&#13;"
      (* There is no way to write this one. *)
      | '\000' -> Buffer.add_string out "\u{FFFD}"
      | c -> Buffer.add_char out c)
    text

let escape text =
  let out = Buffer.create (String.length text) in
  add_escaped out text;
  Buffer.contents out
