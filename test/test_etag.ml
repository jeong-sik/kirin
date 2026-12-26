(** Entity tags: text, comparison and generation. *)

open Alcotest
module Etag = Kirin.Etag

let tag = testable (Fmt.of_to_string Etag.to_string) (fun a b -> a = b)

(* A weak tag with a text of our choice, as a client sends it. *)
let weak text = Option.get (Etag.parse (Printf.sprintf {|W/"%s"|} text))

let test_text () =
  check string "strong" {|"rev-7"|} (Etag.to_string (Etag.strong "rev-7"));
  check string "weak" {|W/"rev-7"|} (Etag.to_string (weak "rev-7"));
  check string "empty" {|""|} (Etag.to_string (Etag.strong ""))

let test_refused_text () =
  let refused text =
    let is_refused make =
      match make text with
      | (_ : Etag.t) -> failf "%S: accepted" text
      | exception Invalid_argument _ -> ()
    in
    is_refused Etag.strong;
    is_refused (fun text -> Etag.map (fun _ -> text) (Etag.strong "a"))
  in
  List.iter refused [ {|a"b|}; "a b"; "a\r\nx: y"; "a\tb"; "a\x7f" ];
  check string "a comma and other characters" {|"a,b\é"|} (Etag.to_string (Etag.strong {|a,b\é|}))

let test_parse () =
  let is expected value = check (option tag) value expected (Etag.parse value) in
  is (Some (Etag.strong "abc")) {|"abc"|};
  is (Some (Etag.strong "a,b")) {| "a,b" |};
  is (Some (Etag.strong "")) {|""|};
  is None "abc";
  is None {|"abc|};
  is None {|"abc" "def"|};
  is None {|"a b"|};
  (* The letter is a capital one (RFC 9110, 8.8.3). *)
  is None {|w/"abc"|};
  is None "W/";
  is None "";
  match Etag.parse {| W/"a,b" |} with
  | Some (Weak text) -> check string "a weak one" "a,b" text
  | Some (Strong _) | None -> fail "a weak one: it is not"

let test_parse_list () =
  let is expected value = check (list tag) value expected (Etag.parse_list value) in
  is [ Etag.strong "a"; weak "b"; Etag.strong "c,d" ] {|"a", W/"b","c,d"|};
  is [ Etag.strong "a" ] {| , "a" ,, |};
  is [ Etag.strong "a"; Etag.strong "c" ] {|"a", b, "c"|};
  is [ Etag.strong "c" ] {|"a"b, "c"|};
  is [] "";
  is [] "*";
  is [] {|"a|}

let test_comparison () =
  let a = Etag.strong "a" and weak_a = weak "a" and b = Etag.strong "b" in
  check bool "two strong ones" true (Etag.equal_strong a (Etag.strong "a"));
  check bool "strong and weak" false (Etag.equal_strong a weak_a);
  check bool "weak and strong" false (Etag.equal_strong weak_a a);
  check bool "two weak ones" false (Etag.equal_strong weak_a weak_a);
  check bool "another text" false (Etag.equal_strong a b);
  check bool "weakly, strong and weak" true (Etag.equal_weak a weak_a);
  check bool "weakly, two weak ones" true (Etag.equal_weak weak_a weak_a);
  check bool "weakly, another text" false (Etag.equal_weak weak_a b)

(* What [printf hello | sha256sum] prints. *)
let hash_of_hello = "2cf24dba5fb0a30e26e83b2ac5b9e29e1b161e5c1fa7425e73043362938b9824"

let test_generate () =
  let expected = Etag.strong (String.sub hash_of_hello 0 32) in
  check tag "the beginning of the SHA-256" expected (Etag.generate "hello");
  check tag "from the hash" expected (Etag.of_sha256 (Digestif.SHA256.of_hex hash_of_hello))

let test_parts () =
  (* What [printf '1:37:release' | sha256sum] prints. *)
  check tag "their hash" (weak "ff52c378d864ec2106630fbdc02d7e83") (Etag.weak [ "3"; "release" ]);
  let differ what a b =
    check bool what false (Etag.equal_weak (Etag.weak a) (Etag.weak b))
  in
  differ "another revision" [ "3"; "release" ] [ "4"; "release" ];
  differ "another release" [ "3"; "release" ] [ "3"; "next" ];
  differ "their order" [ "a"; "b" ] [ "b"; "a" ];
  differ "where the first one ends" [ "ab"; "c" ] [ "a"; "bc" ];
  differ "an empty one more" [ "a" ] [ "a"; "" ];
  differ "a text that looks like two" [ "a1:b" ] [ "a"; "b" ];
  let of_any_text = Etag.weak [ "보고서 \"7\"\r\n" ] in
  check (option tag) "any text" (Some of_any_text) (Etag.parse (Etag.to_string of_any_text))

let test_map () =
  let with_ending = Etag.map (fun text -> text ^ "-gzip") in
  check tag "strong" (Etag.strong "a-gzip") (with_ending (Etag.strong "a"));
  check tag "weak" (weak "a-gzip") (with_ending (weak "a"))

let test_set () =
  let response =
    Kirin.text "a" |> Kirin.with_header "ETag" {|"old"|} |> Kirin.with_etag (weak "new")
  in
  check (list string) "in place of the old one" [ {|W/"new"|} ]
    (Http.Header.get_multi (Kirin.Response.headers response) "etag")

let () =
  let case name test = test_case name `Quick test in
  run "ETag"
    [
      ( "tags",
        [
          case "text" test_text;
          case "text that no tag may have" test_refused_text;
          case "one tag" test_parse;
          case "a list of tags" test_parse_list;
          case "comparison" test_comparison;
          case "the tag of a body" test_generate;
          case "the tag of all parts of a page" test_parts;
          case "another text" test_map;
          case "on a response" test_set;
        ] );
    ]
