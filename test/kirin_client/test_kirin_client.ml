let () =
  Alcotest.run "Kirin_client"
    [
      "Url", Test_url.tests;
      "Address", Test_address.tests;
      "Requests", Test_requests.tests;
      "Responses", Test_responses.tests;
      "Dial", Test_dial.tests;
      "Connections", Test_connections.tests;
      "Time", Test_time.tests;
      "Retry", Test_retry.tests;
      "Redirect", Test_redirect.tests;
      "Cookies", Test_cookies.tests;
      "Events", Test_events.tests;
      "Https", Test_https.tests;
      "Sockets", Test_sockets.tests;
      "Documents", Test_documents.tests;
    ]
