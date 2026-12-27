let () =
  match Sys.argv with
  | [| _; "generate"; directory |] -> Test_certificate.in_another_program directory
  | _ ->
    Alcotest.run "kirin-tls" (Test_flow.tests @ Test_certificate.tests @ Test_server.tests)
