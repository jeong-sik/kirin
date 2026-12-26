(** Hello World example for Kirin *)

let home_handler _req =
  Kirin.html {|
    <html>
    <head><title>Kirin</title></head>
    <body>
      <h1>🦒 Hello, Kirin!</h1>
      <p>OCaml 5.x Eio-native web framework</p>
      <ul>
        <li><a href="/hello/world">Say hello to world</a></li>
        <li><a href="/json">JSON response</a></li>
        <li><a href="/users/42">User profile (path param)</a></li>
      </ul>
    </body>
    </html>
  |}

(* The name can be any text: "/hello/%3Cscript%3E" is <script>. *)
let hello_handler req =
  let name = Kirin.param "name" req in
  Kirin.page
    Kirin.Html.(
      html [ a_lang "en" ]
        [ head [] [ title [] ("Hello " ^ name) ];
          body []
            [ h1 [] [ textf "Hello, %s! 👋" name ]; a [ a_href "/" ] [ text "Back home" ] ] ])

let json_handler _req =
  Kirin.json (`Assoc [
    ("framework", `String "Kirin");
    ("language", `String "OCaml 5.x");
    ("async", `String "Eio (direct-style)");
    ("status", `String "running");
  ])

let user_handler req =
  match int_of_string_opt (Kirin.param "id" req) with
  | None -> Kirin.not_found ()
  | Some id ->
    Kirin.json (`Assoc [
      ("id", `Int id);
      ("name", `String (Printf.sprintf "User %d" id));
      ("email", `String (Printf.sprintf "user%d@example.com" id));
    ])

let routes = Kirin.router [
  Kirin.get "/" home_handler;
  Kirin.get "/hello/:name" hello_handler;
  Kirin.get "/json" json_handler;
  Kirin.get "/users/:id" user_handler;
]

let () =
  Kirin.start ~port:3000
  @@ Kirin.logger
  @@ Kirin.timing
  @@ routes
