(* What Kirin says about itself: its metrics and its log. *)

(* What a metric has for these labels. *)
let measured ?(labels = []) metrics name =
  List.find_map
    (fun (family : Kirin.Metrics.family) ->
      if family.name = name then List.assoc_opt labels family.series else None)
    (Kirin.Metrics.read metrics)

let number ?labels metrics name =
  match measured ?labels metrics name with
  | Some (Number x) -> Some x
  | Some (Distribution _) -> failwith (name ^ " is a histogram")
  | None -> None

(* What [fn] says to the log, as values. *)
let entries_of ?(min_level = Kirin.Logger.Debug) fn =
  let entries = ref [] and lock = Mutex.create () in
  Kirin.Logger.configure ~min_level ();
  Kirin.Logger.redirect (fun entry ->
    Mutex.protect lock (fun () -> entries := entry :: !entries));
  Fun.protect fn ~finally:(fun () ->
    Kirin.Logger.configure ~min_level:Info ~output:stderr ());
  List.rev !entries

(* The lines that it writes meanwhile. *)
let lines_of ~format fn =
  let path = Filename.temp_file "kirin" ".log" in
  Fun.protect ~finally:(fun () -> Sys.remove path) @@ fun () ->
  Out_channel.with_open_bin path (fun output ->
    Kirin.Logger.configure ~format ~output ();
    Fun.protect fn ~finally:(fun () -> Kirin.Logger.configure ~output:stderr ()));
  In_channel.with_open_bin path In_channel.input_lines
