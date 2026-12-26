module Ipaddr = Eio.Net.Ipaddr

type t = Ipaddr.v4v6

let to_string ip = Format.asprintf "%a" Ipaddr.pp ip
let raw (ip : t) = (ip :> string)

(* RFC 4291, section 2.5.5.2: the last four bytes are those of an IPv4 address. *)
let v4_in_v6 = String.make 10 '\000' ^ "\255\255"

let plain ip =
  let bytes = raw ip in
  if String.starts_with ~prefix:v4_in_v6 bytes then
    let length = String.length v4_in_v6 in
    Ipaddr.of_raw (String.sub bytes length (String.length bytes - length))
  else ip

let parse text =
  match Unix.inet_addr_of_string text with
  | ip -> Some (plain (Eio_unix.Net.Ipaddr.of_unix ip))
  | exception Failure _ -> None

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

let is_digit = function '0' .. '9' -> true | _ -> false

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

let is_in ranges ip =
  let bytes = raw ip in
  List.exists
    (fun { first; bits } ->
      String.length first = String.length bytes && String.equal first (first_bits ~bits bytes))
    ranges
