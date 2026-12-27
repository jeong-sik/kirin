(* The dates in [Expires], as browsers read them: draft-ietf-httpbis-rfc6265bis-22,
   §5.1.1. *)

let url = "https://example.com"
let check = Alcotest.(check string)

(* 2026-10-21 07:28:00 and 2069-01-01 00:00:00 *)
let the_date = 1_792_567_680.
let far_away = 3_124_224_000.

(* A cookie with this date, a second before [time] and then. *)
let ends_at time text =
  Test_cookies.visit ~now:(time -. 60.) @@ fun t ~set ~sent ->
  set url [ "a=1; Expires=" ^ text ];
  Kirin_testing.sleep t 59.;
  check (text ^ ": before") "a=1" (sent url);
  Kirin_testing.sleep t 1.;
  check (text ^ ": then") "" (sent url)

let dates () =
  List.iter (ends_at the_date)
    [
      "Wed, 21 Oct 2026 07:28:00 GMT";
      "Wednesday, 21-Oct-26 07:28:00 GMT";
      "Wed Oct 21 07:28:00 2026";
      "Wed, 21-Oct-2026 07:28:00 GMT";
      "Wed, 21 Oct 2026 7:28:0 GMT";
      "21 october 2026 07:28:00";
      "07:28:00 2026 oct/21";
      (* It is a Wednesday, and nobody looks. *)
      "Fri, 21 Oct 2026 07:28:00 GMT";
      (* Nor at the zone. *)
      "Wed, 21 Oct 2026 07:28:00 +0200";
      "Wed, 21 Oct 2026 07:28:00 PST";
      (* The first of each kind counts. *)
      "21 Oct 2026 07:28:00 22 Nov 2027 08:29:01";
      "21st Oct 2026AD 07:28:00Z";
    ];
  ends_at far_away "Tue, 1 Jan 69 00:00:00 GMT";
  ends_at far_away "Tue, 01-Jan-2069 00:00:00 GMT"

(* The cookie is over when it comes. *)
let in_the_past () =
  Test_cookies.visit ~now:the_date @@ fun _ ~set ~sent ->
  List.iter
    (fun text ->
      set url [ "a=1" ];
      set url [ "a=2; Expires=" ^ text ];
      check text "" (sent url))
    [
      "Thu, 01 Jan 1970 00:00:00 GMT";
      "Thu, 1 Jan 70 00:00:00 GMT";
      "Fri, 31-Dec-99 23:59:59 GMT";
      "Mon, 01 Jan 1601 00:00:00 GMT";
    ]

(* Then it is as if there was no date: the cookie lives as long as the visitor. *)
let no_dates () =
  let check_text text =
    Test_cookies.visit ~now:(the_date -. 60.) @@ fun t ~set ~sent ->
    set url [ "a=1; Expires=" ^ text ];
    Kirin_testing.sleep t (401. *. 86_400.);
    check text "a=1" (sent url)
  in
  List.iter check_text
    [
      "";
      "tomorrow";
      "Wed, 21 Oct 2026 07:28 GMT";
      "Wed, 21 Oct 07:28:00 GMT";
      "Wed, Oct 2026 07:28:00 GMT";
      "Wed, 21 10 2026 07:28:00 GMT";
      "Sat, 31 Apr 2027 07:28:00 GMT";
      "Mon, 29 Feb 2027 07:28:00 GMT";
      "Wed, 0 Oct 2026 07:28:00 GMT";
      "Wed, 21 Oct 1600 07:28:00 GMT";
      "Wed, 21 Oct 02026 07:28:00 GMT";
      "Wed, 021 Oct 2026 07:28:00 GMT";
      "Wed, 21 Oct 2026 24:00:00 GMT";
      "Wed, 21 Oct 2026 07:60:00 GMT";
      "Wed, 21 Oct 2026 07:28:60 GMT";
      "Wed, 21 Oct 2026 07:28:000 GMT";
      "Wed, 21 Oct 2026 07-28-00 GMT";
    ]

let tests =
  [
    "dates", `Quick, dates;
    "in the past", `Quick, in_the_past;
    "no dates", `Quick, no_dates;
  ]
