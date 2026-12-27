let run domain_mgr fn =
  let are_recorded = Printexc.backtrace_status () in
  Eio.Domain_manager.run domain_mgr (fun () ->
    Printexc.record_backtrace are_recorded;
    fn ())
