(** The settings of a program, from the environment that it is started in.

    {[
      type settings = { port : int; database : string; debug : bool }

      let settings =
        Kirin.Settings.from_environment
          Kirin.Schema.(
            let+ port = field "PORT" ~default:8000 (int ~minimum:1 ~maximum:65535 ())
            and+ database = field "DATABASE_URL" (string ~min_length:1 ())
            and+ debug = field "DEBUG" ~default:false bool in
            { port; database; debug })
    ]}

    Read them when the program starts. A mistake then ends it at once, and not in the
    middle of the night, when the first request needs the setting:
    {v
    Fatal error: exception Settings in the environment are missing or wrong:
      PORT must be a whole number
      DATABASE_URL is required
    v}
    All mistakes are there at once. What the settings are is not, because one of them
    may be a password.

    @since 3.0.0
    @status stable *)

exception Wrong of Schema.Error.t list

(** [from_environment fields] reads each field from the variable with its name, as
    {!Schema.decode_pairs} does: a {!Schema.bool} can be [true], [1], [yes] or [on], and
    a variable with an empty text counts as missing if its field has a default. One that
    has none, and must not be empty, needs a [~min_length].

    The hosts in ["example.com,www.example.com"] are a {!Schema.map} of a text:
    {[ Kirin.Schema.(map (fun text -> Ok (String.split_on_char ',' text)) (string ())) ]}
    When such a function returns [Error message], the message is in the exception, and so in
    the log. It should say how the setting has to look, and not what it is.

    For a test there is {!Schema.decode_pairs} itself.
    @raise Wrong with everything that is missing or wrong. *)
val from_environment : 'a Schema.fields -> 'a
