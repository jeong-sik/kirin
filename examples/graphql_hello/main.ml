(** Messages for everybody: a GraphQL server with a query, a mutation and a subscription.

    Run: dune exec examples/graphql_hello/main.exe
    Open: http://localhost:8000

    Or listen in one terminal, and say something in another one:
    {v
curl -N -G localhost:8000/graphql \
  --data-urlencode 'query=subscription { messageAdded { id text } }'

curl localhost:8000/graphql -H 'Content-Type: application/json' \
  -d '{"query": "mutation { say(text: \"Hello\") { id author } }"}'
    v} *)

open Kirin_graphql

(* -- What the server knows ------------------------------------------------------------- *)

type message = { id : int; author : string; text : string }

(* With several domains two requests can say something at the very same time. *)
let lock = Mutex.create ()
let messages = ref [] (* the newest first *)
let news : message Kirin.Hub.t = Kirin.Hub.create ()

let newest n = Mutex.protect lock (fun () -> List.filteri (fun i _ -> i < n) !messages)

(* The hub does not wait for anybody, so it gets the messages in the order of their ids. *)
let say author text =
  Mutex.protect lock (fun () ->
    let message = { id = List.length !messages + 1; author; text } in
    messages := message :: !messages;
    Kirin.Hub.publish news message;
    message)

(* -- What clients can ask ---------------------------------------------------------------- *)

let message =
  obj "Message"
    ~fields:
      [ field "id" ~typ:(non_null id) ~args:Arg.[]
          ~resolve:(fun _ message -> string_of_int message.id);
        field "author" ~typ:(non_null string) ~args:Arg.[]
          ~resolve:(fun _ message -> message.author);
        field "text" ~typ:(non_null string) ~args:Arg.[]
          ~resolve:(fun _ message -> message.text) ]

let query =
  [ field "messages" ~doc:"The newest one comes first."
      ~typ:(non_null (list (non_null message)))
      ~args:Arg.[ arg' "last" ~typ:int ~default:(`Int 10) ]
      ~resolve:(fun _ () last -> newest last) ]

let mutations =
  [ io_field "say" ~typ:(non_null message)
      ~args:
        Arg.
          [ arg "text" ~typ:(non_null string);
            arg' "author" ~typ:string ~default:(`String "Somebody") ]
      ~resolve:(fun _ () text author ->
        if String.trim text = "" then Error (error ~code:"EMPTY" "A message needs a text")
        else Ok (say author text)) ]

let subscriptions =
  [ subscription_field "messageAdded" ~typ:(non_null message) ~args:Arg.[]
      ~resolve:(fun _ send ->
        let added = Kirin.Hub.subscribe news in
        let rec go_on () =
          match Kirin.Hub.next added with
          | Message message ->
            send message;
            go_on ()
          | Missed _ -> Error (error ~code:"MISSED_MESSAGES" "Ask for the messages again")
          | Closed -> Ok ()
        in
        go_on ()) ]

(* -- The server ---------------------------------------------------------------------------- *)

let app =
  Kirin.router
    (Kirin.get "/" (fun _ -> Kirin.html Graphiql.page)
     :: routes "/graphql" (schema query ~mutations ~subscriptions) ~context:ignore)

let () = Kirin.start ~port:8000 app
