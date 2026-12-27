(** Domains that Kirin starts itself. *)

(** [run domain_mgr fn] is [Eio.Domain_manager.run domain_mgr fn], and backtraces are recorded
    there if they are here, see [Printexc.record_backtrace]. Since 5.5 OCaml does that itself.
    Before, the log has no backtrace of what fails there, and the program has no place where
    it could ask for them. *)
val run : _ Eio.Domain_manager.t -> (unit -> 'a) -> 'a
