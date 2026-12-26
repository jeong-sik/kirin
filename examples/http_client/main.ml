(** A server that asks other servers.

    - [GET /releases/ocaml/ocaml] asks the API of GitHub for the last release of a
      project.
    - [GET /count] passes an event stream on while it arrives, as a page in front of a
      language model does. The stream comes from another route of this server, so the
      example needs no account anywhere.

    Run with: dune exec examples/http_client/main.exe *)

module Client = Kirin_client

let port = 8000

(* {1 An answer in JSON} *)

type release = {
  name : string;
  published : string option;
}

let release =
  Kirin.Schema.(
    obj
      (let+ name = field "tag_name" (string ())
       and+ published = field "published_at" (nullable (string ())) in
       { name; published }))

let read schema text =
  match Kirin.Json.parse text with
  | Error error -> Error (Kirin.Json.error_message error)
  | Ok value -> Result.map_error Kirin.Schema.Error.summary (Kirin.Schema.decode schema value)

(* Why there is no answer goes to the log: whoever has asked us cannot change it. *)
let no_answer status why =
  Kirin.Logger.warn "the API of GitHub: %s" why;
  Kirin.problem status

let last_release client req =
  let part name = Client.Url.encode (Kirin.param name req) in
  let url =
    Printf.sprintf "https://api.github.com/repos/%s/%s/releases/latest" (part "owner")
      (part "project")
  in
  let headers = [ "Accept", "application/vnd.github+json" ] in
  match Client.get client url ~headers ~retries:2 with
  | Ok { status = `OK; body; _ } -> (
    match read release body with
    | Ok { name; published } ->
      let published = Option.fold published ~none:`Null ~some:(fun time -> `String time) in
      Kirin.json (`Assoc [ "name", `String name; "published", published ])
    | Error why -> no_answer `Bad_gateway why)
  | Ok { status = `Not_found; _ } -> Kirin.not_found ()
  | Ok { status; _ } -> no_answer `Bad_gateway (Http.Status.to_string status)
  | Error ({ reason = Timed_out _; _ } as error) ->
    no_answer `Gateway_timeout (Client.Error.to_string error)
  | Error error -> no_answer `Bad_gateway (Client.Error.to_string error)

(* {1 An answer that takes its time} *)

let source _req =
  Kirin.Sse.stream (fun send ->
    for i = 1 to 10 do
      Kirin.Time_compat.sleep 0.5;
      send (Kirin.Sse.data (string_of_int i))
    done)

let count client _req =
  Kirin.Sse.stream (fun send ->
    let pass_on (event : Client.Events.event) =
      send (Kirin.Sse.event "count" (event.data ^ " of 10"))
    in
    let url = Printf.sprintf "http://127.0.0.1:%d/source" port in
    match
      Client.with_response client `GET url (fun response ->
        Client.Events.iter pass_on (Client.Events.of_body response.body))
    with
    | Ok () -> ()
    | Error error -> Kirin.Logger.warn "the source: %s" (Client.Error.to_string error))

let home _req =
  Kirin.html
    {|<h1>A server that asks other servers</h1>
<p><a href="/releases/ocaml/ocaml">The last release of OCaml</a></p>
<p>Counting: <span id="count"></span></p>
<script>
  const events = new EventSource("/count")
  events.addEventListener("count", e => { document.getElementById("count").textContent = e.data })
</script>|}

let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let client = Client.create ~sw ~env () in
  Kirin.run ~sw ~env ~port
  @@ Kirin.logger
  @@ Kirin.router
       [
         Kirin.get "/" home;
         Kirin.get "/releases/:owner/:project" (last_release client);
         Kirin.get "/source" source;
         Kirin.get "/count" (count client);
       ]
