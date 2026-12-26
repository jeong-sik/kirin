(** Shared by the tests of [kirin.auth]. *)

(** A clock that a test moves. *)
let at seconds =
  let clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time clock seconds;
  clock

(** What [f] writes to the log. The logger is not started in these tests, so it writes at
    once. *)
let logged f =
  let path = Filename.temp_file "kirin-auth" ".log" in
  Fun.protect
    ~finally:(fun () -> Sys.remove path)
    (fun () ->
      Out_channel.with_open_bin path (fun output ->
        Kirin.Logger.configure ~output ();
        Fun.protect ~finally:(fun () -> Kirin.Logger.configure ~output:stderr ()) f);
      In_channel.with_open_bin path In_channel.input_all)

let contains = Test_responses.contains

(** The values of a header, one for each line. *)
let header_lines name resp = Http.Header.get_multi (Kirin.Response.headers resp) name

(** The names in a comma-separated header, in the order of the alphabet. *)
let names name resp =
  header_lines name resp
  |> List.concat_map (String.split_on_char ',')
  |> List.map (fun text -> String.lowercase_ascii (String.trim text))
  |> List.sort_uniq String.compare

(** No cache that several people share may keep this response. *)
let is_private resp =
  let directives = names "cache-control" resp in
  List.mem "private" directives || List.mem "no-store" directives
