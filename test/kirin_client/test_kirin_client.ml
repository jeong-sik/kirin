let () =
  Alcotest.run "Kirin_client"
    [
      "Url", Test_url.tests;
      "Address", Test_address.tests;
      "Requests", Test_requests.tests;
      "Responses", Test_responses.tests;
      "Errors", Test_errors.tests;
      "Dial", Test_dial.tests;
      "Names", Test_names.tests;
      "Connections", Test_connections.tests;
      "Cancellation", Test_cancellation.tests;
      "Time", Test_time.tests;
      "Retry", Test_retry.tests;
      "Redirect", Test_redirect.tests;
      "Cookies", Test_cookies.tests;
      "Cookie_dates", Test_cookie_dates.tests;
      "Same_site", Test_same_site.tests;
      "Events", Test_events.tests;
      "Https", Test_https.tests;
      "Sockets", Test_sockets.tests;
      "Authorities", Test_authorities.tests;
      "Documents", Test_documents.tests;
    ]
