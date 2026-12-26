(* A client of a server for MCP, without a connection between the two. *)

module M = Mcp_messages
module Mcp = Kirin_mcp
module Request = Kirin.Request
module Response = Kirin.Response

let check_json = M.check_json
let at = M.at

let server features = Mcp.server ~name:"test" ~version:"1.2.3" features
let on features = Kirin.router (Mcp.routes (server features) ~access:Mcp.anyone)

let send ?(meth = `POST) ?(path = "/mcp") ?(headers = []) ?body handler =
  handler (Request.make meth path ~headers ?body)

(* A request of 2026-07-28. *)
let ask ?(id = `Int 1) ?token ?(headers = []) handler meth params =
  send handler
    ~headers:(M.headers meth params @ headers)
    ~body:(M.message ~id meth (params @ [ M.meta ?token () ]))

let body response = Yojson.Safe.from_string (Response.body_to_string response)

let result name response =
  Alcotest.(check int) (name ^ ": status") 200 (Response.status_code response);
  match at "result" (body response) with
  | `Null -> Alcotest.failf "%s: %s" name (Response.body_to_string response)
  | result -> result

(* [id] is what the answer has as its id; it may have none. *)
let check_error ?id name ~status ~code response =
  let members = match body response with `Assoc members -> members | _ -> [] in
  Alcotest.(check int) (name ^ ": status") status (Response.status_code response);
  Alcotest.check M.json (name ^ ": code") (`Int code) (at "error.code" (`Assoc members));
  Alcotest.(check (option M.json)) (name ^ ": id") id (List.assoc_opt "id" members)

let call ?token handler name arguments =
  result name (ask ?token handler "tools/call" (M.call name arguments))

let check_failed name why result =
  check_json (name ^ ": an error") "true" (at "isError" result);
  Alcotest.check M.json (name ^ ": for the model")
    (`List [ `Assoc [ ("type", `String "text"); ("text", `String why) ] ])
    (at "content" result)

let refuses name fn =
  match fn () with
  | exception Invalid_argument _ -> ()
  | _ -> Alcotest.failf "%s: it is accepted" name

(* What [f] writes to the log, which is not started here and writes at once. *)
let log_of f =
  let path = Filename.temp_file "kirin-mcp-log" ".txt" in
  Fun.protect ~finally:(fun () -> Sys.remove path) @@ fun () ->
  Out_channel.with_open_bin path (fun output ->
    Kirin.Logger.configure ~format:`Text ~output ();
    Fun.protect ~finally:(fun () -> Kirin.Logger.configure ~format:`Json ~output:stderr ()) f);
  In_channel.with_open_bin path In_channel.input_all

let check_log name wanted log =
  Alcotest.(check bool) (Printf.sprintf "%s: %S in %S" name wanted log) true
    (Test_responses.contains log wanted)
