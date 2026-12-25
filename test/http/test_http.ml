let () =
  Alcotest.run "http"
    [
      ("input", Test_input.tests);
      ("target", Test_target.tests);
      ("head", Test_head.tests);
      ("framing", Test_framing.tests);
      ("body", Test_body.tests);
    ]
