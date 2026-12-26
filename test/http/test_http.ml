let () =
  Alcotest.run "http"
    [
      ("input", Test_input.tests);
      ("target", Test_target.tests);
      ("head", Test_head.tests);
      ("response head", Test_response_head.tests);
      ("framing", Test_framing.tests);
      ("body", Test_body.tests);
      ("timers", Test_timers.tests);
      ("date", Test_date.tests);
      ("connection", Test_connection.tests);
      ("listener", Test_listener.tests);
    ]
