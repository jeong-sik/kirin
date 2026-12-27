module Ipaddr = Eio.Net.Ipaddr

type t = Ipaddr.v4v6

let raw (ip : t) = (ip :> string)

(* Each line of the log has one, and most are of the first kind. A formatter takes much
   longer. *)
let to_string ip =
  Ipaddr.fold ip
    ~v4:(fun ip ->
      let byte i = string_of_int (Char.code (raw ip).[i]) in
      String.concat "." [ byte 0; byte 1; byte 2; byte 3 ])
    ~v6:(fun ip -> Format.asprintf "%a" Ipaddr.pp ip)

(* RFC 4291, section 2.5.5.2: the last four bytes are those of an IPv4 address. *)
let v4_in_v6 = String.make 10 '\000' ^ "\255\255"

let plain ip =
  let bytes = raw ip in
  if String.starts_with ~prefix:v4_in_v6 bytes then
    let length = String.length v4_in_v6 in
    Ipaddr.of_raw (String.sub bytes length (String.length bytes - length))
  else ip

let is_digit = function '0' .. '9' -> true | _ -> false
let is_hex_digit = function '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true | _ -> false

(* These do not ask the system, because one takes 010.0.0.1 for 10.0.0.1 and
   another refuses it. The names of the forms are those of RFC 3986, appendix A. *)

let ipv4 text =
  let dec_octet digits =
    let length = String.length digits in
    let is_plain = length = 1 || (length > 1 && length < 4 && digits.[0] <> '0') in
    if is_plain && String.for_all is_digit digits then
      let n = int_of_string digits in
      if n < 256 then Some (String.make 1 (Char.chr n)) else None
    else None
  in
  match List.map dec_octet (String.split_on_char '.' text) with
  | [ Some a; Some b; Some c; Some d ] -> Some (a ^ b ^ c ^ d)
  | _ -> None

let ipv6 text =
  let h16 digits =
    let length = String.length digits in
    if length > 0 && length < 5 && String.for_all is_hex_digit digits then begin
      let bytes = Bytes.create 2 in
      Bytes.set_uint16_be bytes 0 (int_of_string ("0x" ^ digits));
      Some (Bytes.to_string bytes)
    end
    else None
  in
  let rec groups ~may_end_in_ipv4 = function
    | [] -> Some ""
    | [ last ] when may_end_in_ipv4 && String.contains last '.' -> ipv4 last
    | first :: rest -> (
        match (h16 first, groups ~may_end_in_ipv4 rest) with
        | Some first, Some rest -> Some (first ^ rest)
        | None, _ | _, None -> None)
  in
  let part ~may_end_in_ipv4 = function
    | "" -> Some ""
    | text -> groups ~may_end_in_ipv4 (String.split_on_char ':' text)
  in
  (* Where the first "::" is. *)
  let rec gap_from i =
    match String.index_from_opt text i ':' with
    | Some i when i + 1 < String.length text ->
      if text.[i + 1] = ':' then Some i else gap_from (i + 1)
    | Some _ | None -> None
  in
  let length = 16 in
  match gap_from 0 with
  | None -> (
      match part ~may_end_in_ipv4:true text with
      | Some bytes when String.length bytes = length -> Some bytes
      | Some _ | None -> None)
  | Some gap -> (
      let before = String.sub text 0 gap in
      let after = String.sub text (gap + 2) (String.length text - gap - 2) in
      match (part ~may_end_in_ipv4:false before, part ~may_end_in_ipv4:true after) with
      | Some before, Some after ->
        let missing = length - String.length before - String.length after in
        (* It stands for one group of zeros or more. *)
        if missing >= 2 then Some (before ^ String.make missing '\000' ^ after) else None
      | None, _ | _, None -> None)

let longest = String.length "ffff:ffff:ffff:ffff:ffff:ffff:255.255.255.255"

let parse text =
  if String.length text > longest then None
  else
    let bytes = if String.contains text ':' then ipv6 text else ipv4 text in
    Option.map (fun bytes -> plain (Ipaddr.of_raw bytes)) bytes

let of_peer : Eio.Net.Sockaddr.stream -> t option = function
  | `Tcp (ip, _port) -> Some (plain ip)
  | `Unix _path -> None

type range = {
  first : string;
  bits : int;
}

let bits_of ip = 8 * String.length (raw ip)

let first_bits ~bits bytes =
  String.mapi
    (fun i byte ->
      (* How many of the bits of this byte are among the first ones. *)
      let kept = Int.min 8 (Int.max 0 (bits - (8 * i))) in
      let mask = 0xff lsl (8 - kept) land 0xff in
      Char.chr (Char.code byte land mask))
    bytes

let network ~bits ip =
  if bits < 0 || bits > bits_of ip then
    invalid_arg (Printf.sprintf "Kirin.Ip.network: %s does not have %d bits" (to_string ip) bits);
  Ipaddr.of_raw (first_bits ~bits (raw ip))

let range text =
  let refuse why = invalid_arg (Printf.sprintf "Kirin.Ip.range: %S %s" text why) in
  let address, bits =
    match String.split_on_char '/' text with
    | [ address ] -> (address, None)
    | [ address; bits ] when bits <> "" && String.for_all is_digit bits -> (address, Some bits)
    | _ -> refuse "is no range of addresses, such as 10.0.0.0/8"
  in
  match parse address with
  | None -> refuse "does not begin with an address"
  | Some ip ->
    let bits =
      match bits with
      | None -> bits_of ip
      | Some digits -> (
          match int_of_string_opt digits with
          | Some bits when bits <= bits_of ip -> bits
          | Some _ | None -> refuse "has more bits than its address")
    in
    let first = first_bits ~bits (raw ip) in
    if not (String.equal first (raw ip)) then
      refuse
        (Printf.sprintf "has an address inside of the range, which begins with %s"
           (to_string (Ipaddr.of_raw first)));
    { first; bits }

(* An address of the other kind has another length. *)
let is_in ranges ip =
  List.exists (fun { first; bits } -> String.equal first (first_bits ~bits (raw ip))) ranges
