(* The characters whose code has so many bits. In this order each code is the next
   number after the one before it, with zeros behind it where the codes get longer. So
   the 257 codes in the RFC say nothing more than this.

   What is left over at the end, 30 ones, is the code of EOS, the end of a text.
   Nobody may send it. The bits that fill up the last byte of a text are its
   beginning. *)
let characters =
  [
    5, "012aceiost";
    6, " %-./3456789=A_bdfghlmnpru";
    7, ":BCDEFGHIJKLMNOPQRSTUVWYjkqvwxyz";
    8, "&*,;XZ";
    10, "!\"()?";
    11, "'+|";
    12, "#>";
    13, "\000$@[]~";
    14, "^}";
    15, "<`{";
    19, "\\\195\208";
    20, "\128\130\131\162\184\194\224\226";
    21, "\153\161\167\172\176\177\179\209\216\217\227\229\230";
    22, "\129\132\133\134\136\146\154\156\160\163\164\169\170\173\178\181\185\186\187\189\190\
         \196\198\228\232\233";
    23, "\001\135\137\138\139\140\141\143\147\149\150\151\152\155\157\158\165\166\168\174\175\
         \180\182\183\188\191\197\231\239";
    24, "\009\142\144\145\148\159\171\206\215\225\236\237";
    25, "\199\207\234\235";
    26, "\192\193\200\201\202\205\210\213\218\219\238\240\242\243\255";
    27, "\203\204\211\212\214\221\222\223\241\244\245\246\247\248\250\251\252\253\254";
    28, "\002\003\004\005\006\007\008\011\012\014\015\016\017\018\019\020\021\023\024\025\026\
         \027\028\029\030\031\127\220\249";
    30, "\010\013\022";
  ]

let longest = 30

(* A code with zeros behind it, up to [longest] bits, is a number. All numbers from
   there to the next code begin with this one. So a row of characters has the numbers
   from [first] to [next], and each of them has [step]. *)
type row = {
  bits : int;
  first : int;
  step : int;
  next : int;
  characters : string;
}

let rows =
  let row first (bits, characters) =
    let step = 1 lsl (longest - bits) in
    let next = first + (String.length characters * step) in
    next, { bits; first; step; next; characters }
  in
  let end_of_text, rows = List.fold_left_map row 0 characters in
  let eos =
    { bits = longest; first = end_of_text; step = 1; next = 1 lsl longest; characters = "" }
  in
  Array.of_list (rows @ [ eos ])

(* For each character. *)
let codes = Array.make 256 0
let lengths = Array.make 256 0

let () =
  Array.iter
    (fun { bits; first; step; characters; next = _ } ->
      String.iteri
        (fun i character ->
          codes.(Char.code character) <- (first + (i * step)) lsr (longest - bits);
          lengths.(Char.code character) <- bits)
        characters)
    rows

let length s =
  let bits = ref 0 in
  for i = 0 to String.length s - 1 do
    bits := !bits + lengths.(Char.code s.[i])
  done;
  (!bits + 7) / 8

(* [window] and then ones, [n] of them. *)
let then_ones window n = ((window + 1) lsl n) - 1

let encode out s =
  (* The last [waiting] bits of [window] are not written yet. *)
  let window = ref 0 and waiting = ref 0 in
  for i = 0 to String.length s - 1 do
    let character = Char.code s.[i] in
    window := (!window lsl lengths.(character)) lor codes.(character);
    waiting := !waiting + lengths.(character);
    while !waiting >= 8 do
      waiting := !waiting - 8;
      Buffer.add_uint8 out ((!window lsr !waiting) land 0xff)
    done;
    window := !window land ((1 lsl !waiting) - 1)
  done;
  if !waiting > 0 then Buffer.add_uint8 out (then_ones !window (8 - !waiting))

let rec row_of number i = if number < rows.(i).next then rows.(i) else row_of number (i + 1)

let decode s ~from ~length =
  let shortest = rows.(0).bits in
  let text = Bytes.create (length * 8 / shortest) in
  let until = from + length in
  (* [window] has the next [n] bits. *)
  let rec next position window n written =
    if n < longest && position < until then
      next (position + 1) ((window lsl 8) lor Char.code s.[position]) (n + 8) written
    else begin
      let number =
        if n >= longest then window lsr (n - longest) else then_ones window (longest - n)
      in
      let { bits; first; step = _; characters; next = _ } = row_of number 0 in
      if characters = "" then
        (* Ones up to the end of the last byte, or EOS itself. *)
        if n < 8 then Some (Bytes.sub_string text 0 written) else None
      else if bits > n then None
      else begin
        Bytes.set text written characters.[(number - first) lsr (longest - bits)];
        let n = n - bits in
        next position (window land ((1 lsl n) - 1)) n (written + 1)
      end
    end
  in
  next from 0 0 0
