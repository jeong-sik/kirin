let () =
  Alcotest.run "Kirin_testing"
    [
      "Run", Test_run.tests;
      "Network", Test_network.tests;
      "Stop", Test_stop.tests;
      "Visitor", Test_visitor.tests;
      "Websocket", Test_websocket.tests;
      "Connection", Test_connection.tests;
      "Create", Test_create.tests;
      "Documents", Test_documents.tests;
    ]
