(* alloc.exe PORT [logs] [sample] [owner]: /stats is what the domain of the server has
   allocated so far, and /words says where. *)
let has word = Array.mem word Sys.argv

let samples : (Printexc.raw_backtrace_entry array * string * int, int) Hashtbl.t = Hashtbl.create 5000

let note kind (allocation : Gc.Memprof.allocation) =
  let size = if kind = "major" then allocation.size else 0 in
  let key = (Printexc.raw_backtrace_entries allocation.callstack, kind, size) in
  Hashtbl.replace samples key
    (allocation.n_samples + Option.value (Hashtbl.find_opt samples key) ~default:0);
  None

let rate = 5e-4

let begin_to_sample () =
  ignore
    (Gc.Memprof.start ~sampling_rate:rate ~callstack_size:24
       { Gc.Memprof.null_tracker with alloc_minor = note "minor"; alloc_major = note "major" }
      : Gc.Memprof.t)

let frame slot =
  let place =
    match Printexc.Slot.location slot with
    | Some { filename; line_number; _ } -> Printf.sprintf "%s:%d" filename line_number
    | None -> "?"
  in
  Option.value (Printexc.Slot.name slot) ~default:"?" ^ "@" ^ place

let words _ =
  Gc.Memprof.stop ();
  let out = Buffer.create 100_000 in
  Hashtbl.iter
    (fun (entries, kind, size) count ->
      let frames =
        Array.to_list entries
        |> List.concat_map (fun entry ->
             match Printexc.backtrace_slots_of_raw_entry entry with
             | Some slots -> List.map frame (Array.to_list slots)
             | None -> [])
      in
      Printf.bprintf out "%s\t%d\t%.0f\t%s\n" kind size (float_of_int count /. rate)
        (String.concat "|" frames))
    samples;
  Kirin.text (Buffer.contents out)

let stats _ =
  let minor, promoted, major = Gc.counters () and { Gc.minor_collections; major_collections; heap_words; _ } = Gc.quick_stat () in
  Kirin.text (Printf.sprintf "%.0f %.0f %.0f %d %d %d" minor promoted major minor_collections major_collections heap_words)

let () =
  let port = int_of_string Sys.argv.(1) in
  Kirin.Logger.configure ~min_level:(if has "logs" then Info else Warn) ();
  Eio_main.run @@ fun env ->
  let plain _ = Kirin.text "hello, world" in
  let page _ =
    Kirin.page
      Kirin.Html.(html [] [ body [] [ ul [] (List.init 100 (fun i -> li [] [ textf "Number <%d>" i ])) ] ])
  in
  let json _ =
    Kirin.json (`List (List.init 100 (fun i -> `Assoc [ ("id", `Int i); ("name", `String "somebody") ])))
  in
  let routes =
    Kirin.router
      [ Kirin.get "/plain" plain; Kirin.get "/page" page; Kirin.get "/json" json;
        Kirin.get "/stats" stats; Kirin.get "/words" words ]
  in
  let serve () =
    if has "sample" then begin_to_sample ();
    Eio.Switch.run (fun sw -> Kirin.run ~sw ~env ~port routes)
  in
  if has "owner" then Eio.Domain_manager.run (Eio.Stdenv.domain_mgr env) serve else serve ()
