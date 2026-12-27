type field = string * string

let size_of (name, value) = String.length name + String.length value + 32
let table_size = 4096

(* The fields that both sides know from the start (Appendix A). The first has the
   number 1. *)
let fixed =
  [|
    ":authority", ""; ":method", "GET"; ":method", "POST"; ":path", "/"; ":path", "/index.html";
    ":scheme", "http"; ":scheme", "https"; ":status", "200"; ":status", "204"; ":status", "206";
    ":status", "304"; ":status", "400"; ":status", "404"; ":status", "500";
    "accept-charset", ""; "accept-encoding", "gzip, deflate"; "accept-language", "";
    "accept-ranges", ""; "accept", ""; "access-control-allow-origin", ""; "age", "";
    "allow", ""; "authorization", ""; "cache-control", ""; "content-disposition", "";
    "content-encoding", ""; "content-language", ""; "content-length", "";
    "content-location", ""; "content-range", ""; "content-type", ""; "cookie", ""; "date", "";
    "etag", ""; "expect", ""; "expires", ""; "from", ""; "host", ""; "if-match", "";
    "if-modified-since", ""; "if-none-match", ""; "if-range", ""; "if-unmodified-since", "";
    "last-modified", ""; "link", ""; "location", ""; "max-forwards", "";
    "proxy-authenticate", ""; "proxy-authorization", ""; "range", ""; "referer", "";
    "refresh", ""; "retry-after", ""; "server", ""; "set-cookie", "";
    "strict-transport-security", ""; "transfer-encoding", ""; "user-agent", ""; "vary", "";
    "via", ""; "www-authenticate", "";
  |]

(* What both sides remember (§2.3.2). *)
module Table = struct
  type t = {
    places : field array;  (* a ring *)
    mutable newest : int;  (* its place; the one before it is in the next place *)
    mutable count : int;
    mutable size : int;
    mutable limit : int;
  }

  let nothing = "", ""

  let create () =
    (* As many as there can be when all of them are empty. *)
    let most = table_size / size_of nothing in
    { places = Array.make most nothing; newest = 0; count = 0; size = 0; limit = table_size }

  (* [age] is 0 for the newest one. *)
  let place t age = (t.newest + age) mod Array.length t.places
  let get t age = if age < t.count then Some t.places.(place t age) else None

  let rec forget_down_to t size =
    if t.size > size then begin
      let oldest = place t (t.count - 1) in
      t.size <- t.size - size_of t.places.(oldest);
      t.places.(oldest) <- nothing;
      t.count <- t.count - 1;
      forget_down_to t size
    end

  let set_limit t limit =
    t.limit <- limit;
    forget_down_to t limit

  let fits t field = size_of field <= t.limit

  (* One that does not fit leaves nothing in the table, itself neither (§4.4). *)
  let add t field =
    forget_down_to t (max 0 (t.limit - size_of field));
    if fits t field then begin
      t.newest <- place t (Array.length t.places - 1);
      t.places.(t.newest) <- field;
      t.count <- t.count + 1;
      t.size <- t.size + size_of field
    end
end

(* The number of a field that is remembered. *)
let number_of_age age = Array.length fixed + 1 + age

(* The first bits of a field, or of a change of the table, say what it is (§6). A number
   follows in the rest of the byte. *)
type pattern = {
  mark : int;
  bits : int;  (* for the number *)
}

let known_field = { mark = 0x80; bits = 7 }
let remembered = { mark = 0x40; bits = 6 }
let new_size = { mark = 0x20; bits = 5 }
let secret = { mark = 0x10; bits = 4 }
let not_remembered = { mark = 0x00; bits = 4 }

(* The same for a text (§5.2). *)
let coded_text = { mark = 0x80; bits = 7 }
let plain_text = { mark = 0x00; bits = 7 }

module Decoder = struct
  type t = Table.t

  type error =
    | Malformed of string
    | Too_large

  let create = Table.create

  exception Not_a_block of string

  let malformed why = raise_notrace (Not_a_block why)

  type reader = {
    block : string;
    mutable position : int;
  }

  let at_end r = r.position = String.length r.block

  let byte r =
    if at_end r then malformed "the block ends in the middle of a field";
    let byte = Char.code r.block.[r.position] in
    r.position <- r.position + 1;
    byte

  (* Every number here is the length of something, or its place in a table. *)
  let longest_number = 28

  (* §5.1. [first] is the byte with the pattern. *)
  let number r pattern first =
    let most = (1 lsl pattern.bits) - 1 in
    let rec more n shift =
      if shift > longest_number then malformed "a number is too long";
      let byte = byte r in
      let n = n + ((byte land 0x7f) lsl shift) in
      if byte < 0x80 then n else more n (shift + 7)
    in
    let n = first land most in
    if n < most then n else more n 0

  let text r =
    let first = byte r in
    (* Both patterns have the number in the same bits. *)
    let length = number r plain_text first in
    let from = r.position in
    if length > String.length r.block - from then malformed "a text goes on behind the block";
    r.position <- from + length;
    if first land coded_text.mark = 0 then String.sub r.block from length
    else
      match Huffman.decode r.block ~from ~length with
      | Some text -> text
      | None -> malformed "a text has a code that is none"

  let known t number =
    if number = 0 then malformed "there is no field 0"
    else if number <= Array.length fixed then fixed.(number - 1)
    else
      match Table.get t (number - number_of_age 0) with
      | Some field -> field
      | None -> malformed "a field that nobody has sent"

  let new_field t r pattern first =
    let name =
      match number r pattern first with
      | 0 -> text r
      | number -> fst (known t number)
    in
    name, text r

  let field t r =
    let first = byte r in
    if first >= known_field.mark then known t (number r known_field first)
    else if first >= remembered.mark then begin
      let field = new_field t r remembered first in
      Table.add t field;
      field
    end
    else if first >= new_size.mark then malformed "the size of the table changes behind a field"
    else
      (* Whether it is a secret matters to those who pass it on. *)
      new_field t r not_remembered first

  (* Changes of the size come first in a block (§4.2). *)
  let rec changes_of_size t r =
    if not (at_end r) then begin
      let first = Char.code r.block.[r.position] in
      if first land lnot ((1 lsl new_size.bits) - 1) = new_size.mark then begin
        let size = number r new_size (byte r) in
        if size > table_size then malformed "the table is larger than we have allowed";
        Table.set_limit t size;
        changes_of_size t r
      end
    end

  let decode t ~limit block =
    let r = { block; position = 0 } in
    let rec all fields size =
      if at_end r then if size > limit then Error Too_large else Ok (List.rev fields)
      else begin
        let field = field t r in
        let size = size + size_of field in
        (* One byte can stand for 4 KiB. *)
        all (if size > limit then [] else field :: fields) size
      end
    in
    match changes_of_size t r; all [] 0 with
    | result -> result
    | exception Not_a_block why -> Error (Malformed why)
end

module Encoder = struct
  type t = {
    table : Table.t;
    mutable told : int;  (* the size of the table that the other side knows *)
    mutable smallest : int;  (* that it had since then *)
  }

  let create () = { table = Table.create (); told = table_size; smallest = table_size }

  let set_table_size t size =
    let size = min size table_size in
    Table.set_limit t.table size;
    t.smallest <- min t.smallest size

  let number out pattern n =
    let most = (1 lsl pattern.bits) - 1 in
    let rec more n =
      if n < 0x80 then Buffer.add_uint8 out n
      else begin
        Buffer.add_uint8 out (0x80 lor (n land 0x7f));
        more (n lsr 7)
      end
    in
    if n < most then Buffer.add_uint8 out (pattern.mark lor n)
    else begin
      Buffer.add_uint8 out (pattern.mark lor most);
      more (n - most)
    end

  let text out s =
    let plain = String.length s and coded = Huffman.length s in
    if coded < plain then begin
      number out coded_text coded;
      Huffman.encode out s
    end
    else begin
      number out plain_text plain;
      Buffer.add_string out s
    end

  (* The first number of each name. *)
  let numbers_of_names =
    let numbers = Hashtbl.create (Array.length fixed) in
    Array.iteri
      (fun i (name, _) -> if not (Hashtbl.mem numbers name) then Hashtbl.add numbers name (i + 1))
      fixed;
    numbers

  type found =
    | Field of int
    | Name of int
    | Nothing

  let find t (name, value) =
    let rec in_table age found =
      match Table.get t.table age with
      | None -> found
      | Some (other_name, other_value) ->
        if not (String.equal name other_name) then in_table (age + 1) found
        else if String.equal value other_value then Field (number_of_age age)
        else
          in_table (age + 1)
            (match found with
             | Nothing -> Name (number_of_age age)
             | Name _ | Field _ -> found)
    in
    match Hashtbl.find_opt numbers_of_names name with
    | None -> in_table 0 Nothing
    | Some first ->
      (* The fields with the same name stand together. *)
      let rec in_fixed number =
        if number > Array.length fixed || not (String.equal name (fst fixed.(number - 1))) then
          in_table 0 (Name first)
        else if String.equal value (snd fixed.(number - 1)) then Field number
        else in_fixed (number + 1)
      in
      in_fixed first

  (* Whether the same value is going to come again. *)
  type value =
    | Again
    | Once
    | Secret  (* the next ones who pass it on must not remember it either (§7.1.3) *)

  let value_of = function
    | "set-cookie" | "cookie" | "authorization" | "proxy-authorization" -> Secret
    | "age" | "content-length" | "content-range" | "date" | "etag" | "last-modified" | "location"
      -> Once
    | _ -> Again

  let new_field out pattern found (name, value) =
    (match found with
     | Name known | Field known -> number out pattern known
     | Nothing ->
       number out pattern 0;
       text out name);
    text out value

  let field t out field =
    let found = find t field in
    match value_of (fst field), found with
    | (Again | Once), Field known -> number out known_field known
    | Again, (Name _ | Nothing) when Table.fits t.table field ->
      new_field out remembered found field;
      Table.add t.table field
    | (Again | Once), (Name _ | Nothing) -> new_field out not_remembered found field
    | Secret, (Field _ | Name _ | Nothing) -> new_field out secret found field

  let encode t out fields =
    let size = t.table.limit in
    (* The other side has to forget what did not fit in between (§4.2). *)
    if t.smallest < min t.told size then number out new_size t.smallest;
    if t.smallest < min t.told size || size <> t.told then number out new_size size;
    t.told <- size;
    t.smallest <- size;
    List.iter (field t out) fields
end
