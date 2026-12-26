(** Shared by the tests of [kirin.auth]. *)

(** A clock that a test moves. *)
let at seconds =
  let clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time clock seconds;
  clock

(** [in_server clock f] runs [f] as a server with this clock does. *)
let in_server clock f =
  Kirin.Time_compat.set_clock (clock : Eio_mock.Clock.t :> float Eio.Time.clock_ty Eio.Resource.t);
  Fun.protect ~finally:Kirin.Time_compat.clear_clock f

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

(** Whoever reads the log can tell the errors apart, and each takes one line. *)
let check_messages messages =
  Alcotest.(check int) "texts" (List.length messages)
    (List.length (List.sort_uniq String.compare messages));
  List.iter
    (fun message -> Alcotest.(check bool) message false (String.contains message '\n'))
    messages

(** What people read: the [detail] of a problem, or the whole body. *)
let text resp =
  match Kirin.Response.body resp with
  | Kirin.Response.Problem problem -> Option.value problem.detail ~default:""
  | Kirin.Response.(String _ | Stream _ | Upgrade _) -> Kirin.Response.body_to_string resp

(** An application whose errors look like this: "404 Not Found". *)
let with_own_errors handler =
  Kirin.on_problem
    (fun _req status problem ->
      Kirin.html
        (Printf.sprintf "%d %s" (Http.Status.to_int status) (Kirin.Problem.title ~status problem)))
    handler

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
