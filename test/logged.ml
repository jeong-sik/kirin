(* The lines that [f ()] writes to the log. *)
let by f =
  let path = Filename.temp_file "kirin_test" ".log" in
  Fun.protect ~finally:(fun () -> Sys.remove path) @@ fun () ->
  Out_channel.with_open_bin path (fun output ->
    Kirin.Logger.configure ~output ();
    Fun.protect ~finally:(fun () -> Kirin.Logger.configure ~output:stderr ()) f);
  In_channel.with_open_bin path In_channel.input_all
  |> String.split_on_char '\n'
  |> List.filter (fun line -> line <> "")
