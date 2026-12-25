module Date = Kirin_http.Date

let known () =
  let check seconds expected =
    Alcotest.(check string) expected expected (Date.to_string seconds)
  in
  check 784111777. "Sun, 06 Nov 1994 08:49:37 GMT";
  check 0. "Thu, 01 Jan 1970 00:00:00 GMT";
  check 951782400. "Tue, 29 Feb 2000 00:00:00 GMT";
  check 1798761599.9 "Thu, 31 Dec 2026 23:59:59 GMT"

let every_month_and_day () =
  let day = 86_400. and new_year = 1767225600. in
  let firsts =
    [
      (0, "Thu, 01 Jan"); (31, "Sun, 01 Feb"); (59, "Sun, 01 Mar"); (90, "Wed, 01 Apr");
      (120, "Fri, 01 May"); (151, "Mon, 01 Jun"); (181, "Wed, 01 Jul"); (212, "Sat, 01 Aug");
      (243, "Tue, 01 Sep"); (273, "Thu, 01 Oct"); (304, "Sun, 01 Nov"); (334, "Tue, 01 Dec");
    ]
  in
  List.iter
    (fun (days, expected) ->
      Alcotest.(check string) expected (expected ^ " 2026 00:00:00 GMT")
        (Date.to_string (new_year +. (float_of_int days *. day))))
    firsts

let clock () =
  Eio_mock.Backend.run_full @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  let date = Date.clock clock in
  let check name expected = Alcotest.(check string) name expected (Date.now date) in
  check "at first" "Thu, 01 Jan 1970 00:00:00 GMT";
  let text = Date.now date in
  Eio.Time.sleep clock 0.9;
  Alcotest.(check bool) "the same text for a second" true (Date.now date == text);
  Eio.Time.sleep clock 0.1;
  check "the next second" "Thu, 01 Jan 1970 00:00:01 GMT";
  Eio.Time.sleep clock 3600.;
  check "later" "Thu, 01 Jan 1970 01:00:01 GMT"

let tests =
  [
    Alcotest.test_case "known dates" `Quick known;
    Alcotest.test_case "every month and day" `Quick every_month_and_day;
    Alcotest.test_case "the clock" `Quick clock;
  ]
