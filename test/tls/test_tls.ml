let () =
  Alcotest.run "kirin.tls" (Test_flow.tests @ Test_certificate.tests @ Test_server.tests)
