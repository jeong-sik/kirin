module V4 = Ipaddr.V4
module V6 = Ipaddr.V6

(* https://www.iana.org/assignments/iana-ipv4-special-registry *)
let not_public_v4 =
  List.map V4.Prefix.of_string_exn
    [
      "0.0.0.0/8"; (* this network *)
      "10.0.0.0/8"; (* private *)
      "100.64.0.0/10"; (* between a provider and its customers *)
      "127.0.0.0/8"; (* this machine *)
      "169.254.0.0/16"; (* this link, and the metadata of clouds *)
      "172.16.0.0/12"; (* private *)
      "192.0.0.0/24"; (* protocols *)
      "192.0.2.0/24"; (* documentation *)
      "192.88.99.0/24"; (* the way to 6to4, no longer in use *)
      "192.168.0.0/16"; (* private *)
      "198.18.0.0/15"; (* measurements inside a network *)
      "198.51.100.0/24"; (* documentation *)
      "203.0.113.0/24"; (* documentation *)
      "224.0.0.0/4"; (* multicast *)
      "240.0.0.0/4"; (* reserved, and broadcast *)
    ]

(* The only range that is given out for the internet, and what is special inside of
   it: https://www.iana.org/assignments/iana-ipv6-special-registry *)
let global_v6 = V6.Prefix.of_string_exn "2000::/3"

let not_public_v6 =
  List.map V6.Prefix.of_string_exn
    [
      "2001::/23"; (* protocols, among them Teredo *)
      "2001:db8::/32"; (* documentation *)
      "2002::/16"; (* 6to4, which has any IPv4 address inside *)
      "3fff::/20"; (* documentation *)
    ]

(* The last four bytes are an IPv4 address, and that is where a packet goes. *)
let with_v4_inside =
  List.map V6.Prefix.of_string_exn
    [
      "::ffff:0:0/96"; (* the same as the IPv4 address *)
      "64:ff9b::/96"; (* through a translator, on a network that has only IPv6 *)
    ]

let is_public_v4 address =
  not (List.exists (fun range -> V4.Prefix.mem address range) not_public_v4)

let is_public_v6 address =
  let is_in = List.exists (fun range -> V6.Prefix.mem address range) in
  if is_in with_v4_inside then is_public_v4 (V4.of_octets_exn ~off:12 (V6.to_octets address))
  else V6.Prefix.mem address global_v6 && not (is_in not_public_v6)

let is_public (address : Eio.Net.Ipaddr.v4v6) =
  match Ipaddr.of_octets_exn (address :> string) with
  | V4 address -> is_public_v4 address
  | V6 address -> is_public_v6 address
