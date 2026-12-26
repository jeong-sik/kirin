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

let parse text expected =
  Alcotest.(check (option (float 0.))) (Printf.sprintf "%S" text) expected (Date.parse text)

let read_back () =
  let known = Some 784111777. in
  parse "Sun, 06 Nov 1994 08:49:37 GMT" known;
  parse "Sunday, 06-Nov-94 08:49:37 GMT" known;
  parse "Sun Nov  6 08:49:37 1994" known;
  parse "Wed Nov 16 08:49:37 1994" (Some (784111777. +. (10. *. 86_400.)));
  parse "Tue, 29 Feb 2000 00:00:00 GMT" (Some 951782400.);
  parse "Thu, 01 Mar 1900 00:00:00 GMT" (Some (-2203891200.));
  (* A leap second is the first one of the next minute. *)
  parse "Sat, 31 Dec 2016 23:59:60 GMT" (Some 1483228800.);
  (* 1 January was a Friday in 2027 and a Saturday in 1927. *)
  parse "Friday, 01-Jan-27 00:00:00 GMT" (Some 1798761600.);
  parse "Saturday, 01-Jan-27 00:00:00 GMT" (Some (-1356998400.))

let no_dates () =
  List.iter
    (fun text -> parse text None)
    [
      ""; "GMT"; "Sun"; "784111777"; "Sun, 06 Nov 1994 08:49:37"; "Sun, 06 Nov 1994 08:49:37 UTC";
      "Sun, 06 Nov 1994 08:49:37 GMT "; "Sun,  06 Nov 1994 08:49:37 GMT"; "sun, 06 nov 1994 08:49:37 gmt";
      "Sun, 6 Nov 1994 08:49:37 GMT"; "Sun, 06 Nov 94 08:49:37 GMT"; "Sun, 06 Nov 1994 8:49:37 GMT";
      "Sun, 06 Nov 1994 08:49 GMT"; "Sun, 06 Nov 1994 24:00:00 GMT"; "Sun, 06 Nov 1994 08:60:00 GMT";
      "Sun, 06 Nov 1994 08:49:61 GMT"; "Sun, +6 Nov 1994 08:49:37 GMT"; "Sun 06 Nov 1994 08:49:37 GMT";
      "Mon, 06 Nov 1994 08:49:37 GMT"; "Fri, 30 Feb 2001 00:00:00 GMT"; "Thu, 29 Feb 1900 00:00:00 GMT";
      "Sun, 00 Nov 1994 00:00:00 GMT"; "Sun, 06-Nov-94 08:49:37 GMT"; "Sunday, 06-Nov-1994 08:49:37 GMT";
      "Sun Nov 6 08:49:37 1994"; "Sun Nov 06 08:49:37 1994 GMT"; "Sunday Nov  6 08:49:37 1994";
    ]

let any_time =
  let year_9999 = 253_402_300_799 in
  QCheck2.Test.make ~name:"what is written is read" ~count:2_000
    QCheck2.Gen.(int_range 0 year_9999)
    (fun seconds ->
      let seconds = float_of_int seconds in
      Date.parse (Date.to_string seconds) = Some seconds)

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
    Alcotest.test_case "read" `Quick read_back;
    Alcotest.test_case "no dates" `Quick no_dates;
    QCheck_alcotest.to_alcotest any_time;
    Alcotest.test_case "the clock" `Quick clock;
  ]
