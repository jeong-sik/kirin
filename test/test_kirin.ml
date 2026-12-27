(** Kirin Test Suite
    Thin runner that aggregates all per-module test suites.
*)

let () =
  Alcotest.run "Kirin" [
    ("Response", Test_response_suite.tests);
    ("Router", Test_router_suite.router_tests);
    ("Handler", Test_router_suite.handler_tests);
    ("Cookie", Test_cookie_suite.tests);
    ("Template", Test_template_suite.tests);
    ("Secure_random", Test_secure_random_suite.tests);
    ("Query", Test_query_suite.query_tests);
  ]
