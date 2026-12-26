"""Bugs on purpose, the second list. Each is (what it is, path, the code as it is, the code with the bug)."""

W, C, R, F = 'lib/mcp/watch.ml', 'lib/mcp/calls.ml', 'lib/mcp/running.ml', 'lib/mcp/feature.ml'
S, E, D, A = 'lib/mcp/server.ml', 'lib/mcp/endpoint.ml', 'lib/mcp/stdio.ml', 'lib/mcp/access.ml'
H = 'lib/http/connection.ml'

OVERWRITTEN = (R, '(Atomic.compare_and_set highest before report || becomes_highest highest report)', '(Atomic.set highest report; true)')

ALL = [
    # the two that nobody has noticed in the first list
    ('a call stays in the table', C, '    ~finally:(fun () -> ignore (take t key (fun other -> other == cancel) : unit Eio.Promise.u list))\n', '    ~finally:ignore\n'),
] + [(f'two domains can overwrite each other, try {i}',) + OVERWRITTEN for i in range(1, 11)] + [
    # what is new since then
    ('nobody asks the fiber after the choice of a server', W, '    let value = fn () in\n    check_fiber ();\n    value)', '    fn ())'),
    ('nobody catches what the id of a caller raises', E, 'Watch.prepare watch "the id of the caller" (fun () -> client_of t req principal)', 'Some (client_of t req principal)'),
    ('a call goes from one fiber to the next', D, 'match Server.answer server watch era meth params with', 'match Eio.Fiber.first (fun () -> Server.answer server watch era meth params) Eio.Fiber.await_cancel with'),
    ('the log does not say what has failed before a call', W, '  guard t ~what:(fun () -> what) (fun () ->', '  guard t ~what:(fun () -> ignore what; in_words t) (fun () ->'),
    # tests that no bug has made fail so far
    ('a slow client loses the answer', R, '    | Message () | Missed _ -> next t\n', '    | Message () -> next t\n    | Missed _ -> Cancelled\n'),
    ('a body that is too long is no message', E, 'match Jsonrpc.read (Request.body req) with', 'match Jsonrpc.read (try Request.body req with _ -> "") with'),
    ('a caller keeps the first server', S, 'let choose server_of = Chosen server_of\n', '''let choose server_of =
  let first = Hashtbl.create 1 in
  Chosen
    (fun principal ->
      match Hashtbl.find_opt first principal with
      | Some server -> server
      | None -> let server = server_of principal in Hashtbl.add first principal server; server)
'''),
    ('a DELETE says that it has ended something', E, '(`DELETE, not_allowed);', '(`DELETE, fun _ -> Response.empty `Ok);'),
    ('what comes in the last moment does not count', 'lib/http/timers.ml', '  | result -> Ok result\n', '  | result -> if !ended then Error `Timeout else Ok result\n'),
    # promises without a bug so far
    ('a resource counts as a tool', W, '| "resources/read" -> Some (`Resource, "uri")', '| "resources/read" -> Some (`Tool, "uri")'),
    ('clients get another schema', F, '~input:(check_json ~fn input)', '~input:(ignore (check_json ~fn input); `Assoc [ ("type", `String "object") ])'),
    ('the schema of a JSON tool in any bytes', F, '~input:(check_json ~fn input)', '~input:input'),
    ('the error of a prompt is an internal error', S, 'Result.map_error (Jsonrpc.error Invalid_params) (prompt.get arguments call)', 'Result.map_error (Jsonrpc.error Internal_error) (prompt.get arguments call)'),
    ('nobody says that the work has ended', R, 'Fun.protect ~finally:(fun () -> Hub.close hub) (fun () -> work ~report)', 'work ~report'),
    ('the work goes on after the end of the input', D, 'until_the_end (fun () -> reply era ~report)', 'Some (reply era ~report)'),
    ('the next request does not wait for forked work', H, 'fork = (fun fn -> fork ~sw fn);', 'fork = (fun fn -> fork ~sw:c.sw fn);'),
    ('the empty scope is one', A, 'List.filter (( <> ) "") (List.concat_map', '(List.concat_map'),
    ('a document of a template without its address', S, '      Watch.found watch (Some resource.address);\n', ''),
    ('an address of the authorization server that nobody has looked at', A, '  List.iter check_authorization_server authorization_servers;\n', '  ignore check_authorization_server;\n'),
]
