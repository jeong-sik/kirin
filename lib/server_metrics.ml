type accept_error = No_resources | Connection_lost

type t = {
  durations : Finished.t Metrics.histogram;
  requests : unit Metrics.gauge;
  connections : unit Metrics.counter;
  open_connections : unit Metrics.gauge;
  limit : unit Metrics.gauge;
  limit_reached : unit Metrics.counter;
  accept_errors : accept_error Metrics.counter;
  upgraded : unit Metrics.gauge;
  event_streams : unit Metrics.gauge;
  background : unit Metrics.gauge;
}

(* -- Labels ----------------------------------------------------------------- *)

(* The methods that OpenTelemetry knows. A client can make up others. *)
let method_of ({ head; _ } : Finished.t) =
  match head with
  | None -> "_OTHER"
  | Some { meth; _ } -> (
      match meth with
      | `GET | `HEAD | `POST | `PUT | `DELETE | `CONNECT | `OPTIONS | `TRACE | `PATCH ->
        Http.Method.to_string meth
      | `Other "QUERY" -> "QUERY"
      | `Other _ -> "_OTHER")

let route_of ({ route; _ } : Finished.t) = Option.value route ~default:""

let status_of ({ status; _ } : Finished.t) =
  Option.fold status ~none:"" ~some:(fun status -> string_of_int (Http.Status.to_int status))

let is_error_of_server status = Http.Status.to_int status >= 500

let error_of (request : Finished.t) =
  match request.ending, request.status with
  | Whole, Some status when is_error_of_server status -> status_of request
  | Whole, (Some _ | None) -> ""
  | (Cut | Stalled | Client_left | Stopped), _ -> Finished.ending_to_string request.ending

(* -- The process ------------------------------------------------------------ *)

let started = Unix.gettimeofday ()

(* A line "VmRSS:     12345 kB" on Linux. *)
let resident_memory () =
  let bytes line = Scanf.sscanf_opt line "VmRSS: %d kB" (fun kib -> float_of_int (kib * 1024)) in
  match In_channel.with_open_bin "/proc/self/status" In_channel.input_lines with
  | lines -> List.find_map bytes lines
  | exception Sys_error _ -> None

let open_descriptors () =
  match Sys.readdir "/dev/fd" with
  (* One of them is there to read the directory. *)
  | names -> Some (float_of_int (Array.length names - 1))
  | exception Sys_error _ -> None

let add_process metrics =
  Metrics.counter_of metrics "process_cpu_seconds_total" Sys.time
    ~help:"Seconds that the program has used of all cores.";
  Metrics.gauge_of metrics "process_start_time_seconds" (fun () -> started)
    ~help:"When the program has started, in seconds since 1970.";
  Metrics.Private.gauge_of_some metrics "process_open_fds" open_descriptors
    ~help:"Descriptors that are open: files, sockets and pipes.";
  Metrics.Private.gauge_of_some metrics "process_resident_memory_bytes" resident_memory
    ~help:"Memory of the program that is not swapped out.";
  let of_gc read () = float_of_int (read (Gc.quick_stat ())) in
  Metrics.gauge_of metrics "ocaml_gc_heap_bytes"
    (of_gc (fun gc -> gc.heap_words * (Sys.word_size / 8)))
    ~help:"Size of the major heap.";
  Metrics.counter_of metrics "ocaml_gc_minor_collections_total"
    (of_gc (fun gc -> gc.minor_collections))
    ~help:"Minor collections. All domains stand still for each.";
  Metrics.counter_of metrics "ocaml_gc_major_collections_total"
    (of_gc (fun gc -> gc.major_collections))
    ~help:"Cycles of the major collection."

(* -- The server ------------------------------------------------------------- *)

let create =
  Metrics.Private.once @@ fun metrics ->
  let server =
    {
      durations =
        Metrics.histogram_by metrics "http_server_request_duration_seconds"
          ~help:"From the first byte of a request to the last one of its response."
          [ ("http_request_method", method_of); ("http_route", route_of);
            ("http_response_status_code", status_of); ("error_type", error_of) ];
      requests =
        Metrics.gauge metrics "http_server_active_requests" ~help:"Requests that are not over.";
      connections =
        Metrics.counter metrics "kirin_connections_total" ~help:"Connections that were accepted.";
      open_connections =
        Metrics.gauge metrics "kirin_active_connections" ~help:"Connections that are open.";
      limit =
        Metrics.gauge metrics "kirin_connections_limit" ~help:"How many connections may be open.";
      limit_reached =
        Metrics.counter metrics "kirin_connections_limit_reached_total"
          ~help:"How often all places for connections were taken.";
      accept_errors =
        Metrics.counter_by metrics "kirin_accept_errors_total"
          ~help:"Connections that could not be accepted."
          [ ("error_type", function
              | No_resources -> "no_resources"
              | Connection_lost -> "connection_lost") ];
      upgraded =
        Metrics.gauge metrics "kirin_upgraded_connections"
          ~help:"Connections with another protocol than HTTP, such as WebSockets.";
      event_streams =
        Metrics.gauge metrics "kirin_event_streams" ~help:"Event streams that are open.";
      background =
        Metrics.gauge metrics "kirin_background_tasks"
          ~help:"Work that goes on after its request.";
    }
  in
  List.iter
    (fun error -> Metrics.inc server.accept_errors error ~by:0)
    [ No_resources; Connection_lost ];
  Metrics.counter_of metrics "kirin_log_lines_lost_total"
    (fun () -> float_of_int (Logger.lost ()))
    ~help:"Lines of the log that nobody has read in time.";
  add_process metrics;
  server

let finished { durations; _ } (request : Finished.t) =
  Metrics.observe durations request request.seconds

let during gauge fn =
  Metrics.add gauge () 1.;
  Fun.protect fn ~finally:(fun () -> Metrics.add gauge () (-1.))

let during_request { requests; _ } fn = during requests fn
let during_upgrade { upgraded; _ } fn = during upgraded fn
let during_events { event_streams; _ } fn = during event_streams fn
let during_background { background; _ } fn = during background fn

let while_open { limit; _ } ~max_connections fn =
  let places = float_of_int max_connections in
  Metrics.add limit () places;
  Fun.protect fn ~finally:(fun () -> Metrics.add limit () (-.places))

let on_event t (event : Kirin_http.Listener.event) =
  match event with
  | Opened ->
    Metrics.inc t.connections ();
    Metrics.add t.open_connections () 1.
  | Closed -> Metrics.add t.open_connections () (-1.)
  | Full _ -> Metrics.inc t.limit_reached ()
  | Cannot_accept _ -> Metrics.inc t.accept_errors No_resources
  | Not_opened _ -> Metrics.inc t.accept_errors Connection_lost
  | Failed _ -> ()
