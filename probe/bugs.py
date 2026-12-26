"""Bugs on purpose, the third list. Each is (what it is, path, the code as it is, the code with the bug)."""

W, E, D = 'lib/mcp/watch.ml', 'lib/mcp/endpoint.ml', 'lib/mcp/stdio.ml'

ALL = [
    # as it was before: one fiber chooses the server, and then a switch begins for the call
    ('a call goes from one fiber to the next', D, '''        match Server.answer server watch era meth params with
        | Unknown_method error -> Error error
        | At_once reply -> reply
        | Work work -> work ~report)
''', '''        match Eio.Fiber.first (fun () -> Server.answer server watch era meth params) Eio.Fiber.await_cancel with
        | Unknown_method error -> Error error
        | At_once reply -> reply
        | Work work -> Eio.Switch.run (fun _ -> work ~report))
'''),
    ('a DELETE says that it has ended something', E, '(`DELETE, not_allowed);', '(`DELETE, fun _ -> Response.empty `OK);'),
]
