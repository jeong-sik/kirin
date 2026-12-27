let () =
  Alcotest.run "Kirin_testing"
    [
      "Run", Test_run.tests;
      "Time", Test_time.tests;
      "Network", Test_network.tests;
      "Pieces", Test_pieces.tests;
      "Chance", Test_chance.tests;
      "By_hand", Test_by_hand.tests;
      "Stop", Test_stop.tests;
      "Visitor", Test_visitor.tests;
      "Websocket", Test_websocket.tests;
      "Connection", Test_connection.tests;
      "Create", Test_create.tests;
      "Documents", Test_documents.tests;
    ]
