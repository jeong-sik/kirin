let () =
  Alcotest.run "http"
    [
      ("input", Test_input.tests);
      ("target", Test_target.tests);
      ("head", Test_head.tests);
      ("response head", Test_response_head.tests);
      ("framing", Test_framing.tests);
      ("hpack", Test_hpack.tests);
      ("frame", Test_frame.tests);
      ("field section", Test_field_section.tests);
      ("body", Test_body.tests);
      ("timers", Test_timers.tests);
      ("slices", Test_slices.tests);
      ("output", Test_output.tests);
      ("date", Test_date.tests);
      ("inbox", Test_inbox.tests);
      ("outbox", Test_outbox.tests);
      ("connection", Test_connection.tests);
      ("http2", Test_http2.tests);
      ("load", Test_load.tests);
      ("secure", Test_secure.tests);
      ("listener", Test_listener.tests);
    ]
