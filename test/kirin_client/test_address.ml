let is_public text =
  Kirin_client.Address.is_public
    (Eio.Net.Ipaddr.of_raw (Ipaddr.to_octets (Ipaddr.of_string_exn text)))

let check expected addresses =
  List.iter (fun text -> Alcotest.(check bool) text expected (is_public text)) addresses

(* The first and the last address of each range, and their neighbours outside. *)
let v4 () =
  check false
    [
      "0.0.0.0"; "0.255.255.255"; "10.0.0.0"; "10.255.255.255"; "100.64.0.0"; "100.127.255.255";
      "127.0.0.1"; "127.255.255.255"; "169.254.0.0"; "169.254.169.254"; "172.16.0.0"; "172.31.255.255";
      "192.0.0.1"; "192.0.2.1"; "192.88.99.1"; "192.168.0.0"; "192.168.255.255"; "198.18.0.0";
      "198.19.255.255"; "198.51.100.1"; "203.0.113.1"; "224.0.0.1"; "239.255.255.255"; "240.0.0.1";
      "255.255.255.255";
    ];
  check true
    [
      "1.0.0.0"; "9.255.255.255"; "11.0.0.0"; "100.63.255.255"; "100.128.0.0"; "126.255.255.255";
      "128.0.0.0"; "169.253.255.255"; "169.255.0.0"; "172.15.255.255"; "172.32.0.0"; "192.0.1.0";
      "192.167.255.255"; "192.169.0.0"; "198.17.255.255"; "198.20.0.0"; "203.0.114.0"; "223.255.255.255";
    ]

let v6 () =
  check false
    [
      "::"; "::1"; "fe80::1"; "fc00::1"; "fdff::1"; "fec0::1"; "ff02::1"; "100::1"; "2001::1";
      "2001:1ff::1"; "2001:db8::1"; "2002::1"; "2002:808:808::1"; "3fff::1"; "3fff:fff::1"; "4000::1";
      "5f00::1"; "64:ff9b:1::1";
    ];
  check true [ "2000::1"; "2001:200::1"; "2001:4860:4860::8888"; "2606:4700::1111"; "3ffe::1"; "3fff:1000::1" ]

(* A packet to one of these goes to the IPv4 address inside of it. *)
let v4_inside () =
  check false
    [ "::ffff:127.0.0.1"; "::ffff:10.0.0.1"; "::ffff:169.254.169.254"; "64:ff9b::a00:1"; "64:ff9b::7f00:1" ];
  check true [ "::ffff:8.8.8.8"; "64:ff9b::808:808" ]

let tests =
  [
    Alcotest.test_case "IPv4" `Quick v4;
    Alcotest.test_case "IPv6" `Quick v6;
    Alcotest.test_case "IPv4 inside of IPv6" `Quick v4_inside;
  ]
