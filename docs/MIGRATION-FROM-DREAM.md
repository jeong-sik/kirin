# Dream → Kirin Migration Guide

Dream에서 Kirin으로 마이그레이션하는 가이드입니다.

## 왜 Kirin?

| 특징 | Dream | Kirin |
|------|-------|-------|
| **Async 모델** | Lwt (모나딕) | Eio (직접 스타일) |
| **OCaml 버전** | 4.x / 5.x | 5.x only |
| **코드 스타일** | `let%lwt`, `>>=` | 일반 함수 호출 |
| **멀티코어** | 제한적 | Domain 기반 병렬 |

## 설치

```bash
# Dream 제거 (선택)
opam remove dream

# Kirin 설치
opam pin add kirin git+https://github.com/jeong-sik/kirin.git
```

HTTPS, 데이터베이스, HTTP 클라이언트, GraphQL 은 패키지가 따로 있습니다. 필요한 것만 설치합니다.
[API 문서의 Packages 장](./API.md#packages)에 표가 있습니다.

## dune 파일 변경

```diff
(executable
 (name main)
- (libraries dream)
+ (libraries kirin)
)
```

## 기본 서버

### Dream
<!-- not checked: Dream -->
```ocaml
let () =
  Dream.run
  @@ Dream.logger
  @@ Dream.router [
    Dream.get "/" (fun _ -> Dream.html "Hello!");
  ]
```

### Kirin
```ocaml
let () =
  Kirin.start ~port:8080
  @@ Kirin.router [
    Kirin.get "/" (fun _ -> Kirin.html "Hello!");
  ]
```

**차이점:** `Dream.run` → `Kirin.start ~port:8080`, `~interface:"0.0.0.0"` → `~host:"0.0.0.0"`.
둘 다 따로 적지 않으면 같은 컴퓨터에서만 접속할 수 있습니다.
`Dream.logger`에 해당하는 미들웨어는 없습니다. 서버가 요청마다 로그를 한 줄씩 남깁니다.

## 로그

### Dream
<!-- not checked: Dream -->
```ocaml
let log = Dream.sub_log "shop"
let () = Dream.initialize_log ~level:`Info ()

let sign_up request =
  log.info (fun log -> log ~request "Signed up: %i" user_id);
  Dream.empty `OK
```

### Kirin
```ocaml
let () = Kirin.Logger.configure ~min_level:Info ()

let sign_up _req =
  Kirin.Logger.info "Signed up" ~ctx:[ ("user", `Int user_id) ];
  Kirin.empty `OK
```

**차이점:**
- `~request`를 넘기지 않습니다. 요청을 처리하면서 쓴 줄에는 어디서 썼든 그 요청의 id가 붙습니다. 응답의 `X-Request-Id`와 같은 값입니다.
- 터미널에는 글로, 파일이나 파이프에는 JSON으로 나갑니다. `configure ~format`으로 하나만 쓰게 할 수 있습니다.
- `Logs`로 쓰는 라이브러리의 줄도 같은 로그에 나옵니다. `Logs`의 reporter를 직접 정했다면 그대로 둡니다.
- 지표(Prometheus)와 추적(OpenTelemetry)은 서버 설정의 `metrics`와 `tracer`입니다. [API.md](./API.md#logs-metrics-and-traces)에 있습니다.

## 라우팅

### Dream
<!-- not checked: Dream -->
```ocaml
Dream.router [
  Dream.get "/users/:id" (fun req ->
    let id = Dream.param req "id" in
    Dream.html ("User: " ^ id));

  Dream.post "/users" (fun req ->
    let%lwt body = Dream.body req in
    Dream.json body);
]
```

### Kirin
```ocaml
Kirin.router [
  Kirin.get "/users/:id" (fun req ->
    let id = Kirin.param "id" req in  (* 순서 다름! *)
    Kirin.page (Kirin.Html.textf "User: %s" id));

  Kirin.post "/users" (fun req ->
    let body = Kirin.Request.body req in  (* let%lwt 불필요 *)
    Kirin.json (`String body));
]
```

**차이점:**
- `Dream.param req "id"` → `Kirin.param "id" req` (인자 순서)
- `let%lwt body = ...` → `let body = ...` (Lwt 불필요)
- 라우트를 적은 순서는 상관없습니다. `/users/new`가 `/users/:id`보다 늘 먼저입니다. 같은 요청을 받는 라우트가 둘이면 시작할 때 오류로 끝납니다.
- `Dream.scope "/admin" [...]`은 `Kirin.scope "/admin" [...]`입니다. 그 아래의 없는 주소도 미들웨어를 거치고, 바깥의 `/*`가 가로채지 않습니다. `Dream.scope "/"`처럼 접두어 없이 묶을 때는 `Kirin.through [...]`를 씁니다.
- `/static/**`는 `/static/*`입니다. 나머지 경로는 `Kirin.rest req`가 조각 목록으로 줍니다.

## 오류 응답

### Dream
<!-- not checked: Dream -->
```ocaml
Dream.run ~error_handler:(Dream.error_template my_page) ...

Dream.empty `Not_Found
```

### Kirin
<!-- with
module Layout : sig val page : Kirin.Request.t -> title:string -> string end
-->
```ocaml
let my_page req status problem =
  Kirin.html (Layout.page req ~title:(Kirin.Problem.title ~status problem))

let () = Kirin.start @@ Kirin.on_problem my_page @@ Kirin.router routes

(* 핸들러에서 *)
Kirin.not_found ()
Kirin.problem `Conflict ~detail:"이미 예약된 자리입니다."
```

핸들러는 상태와 이유만 정하고, 글은 `on_problem`이 씁니다. 없는 주소, 예외, 잘못된 입력도 같은 길로 옵니다.
`on_problem`이 없으면 브라우저에는 작은 페이지, 나머지에는 JSON이 갑니다.

## JSON 응답

### Dream
<!-- not checked: Dream -->
```ocaml
Dream.json {|{"status": "ok"}|}

(* 또는 yojson 사용 시 *)
Dream.json (Yojson.Safe.to_string json)
```

### Kirin
```ocaml
Kirin.json (`Assoc [("status", `String "ok")])

(* Yojson.Safe.t를 직접 전달 *)
```

**차이점:** Kirin은 `Yojson.Safe.t`를 직접 받음

## Request 접근

### Dream
<!-- not checked: Dream -->
```ocaml
let%lwt body = Dream.body req in
let headers = Dream.all_headers req in
let method_ = Dream.method_ req in
let path = Dream.target req in
let query = Dream.query req "key" in
```

### Kirin
```ocaml
let body = Kirin.Request.body req          (* 동기 *)
let headers = Kirin.Request.headers req
let method_ = Kirin.Request.meth req
let path = Kirin.Request.path req
let query = Kirin.Request.query "key" req  (* string option *)
```

## Response 생성

### Dream
<!-- not checked: Dream -->
```ocaml
Dream.respond "text"
Dream.html "<h1>Hi</h1>"
Dream.json "{}"
Dream.redirect "/login"
Dream.empty `Not_Found
```

### Kirin
```ocaml
Kirin.text "text"
Kirin.html "<h1>Hi</h1>"
Kirin.json (`Assoc [])
Kirin.redirect "/login"
Kirin.empty `Not_found
```

## HTML

### Dream
<!-- not checked: Dream -->
```ocaml
(* hello.eml.ml *)
let render name =
  <html><body><h1>Hello, <%s name %>!</h1></body></html>

let hello req = Dream.html (render (Dream.param req "name"))
```

### Kirin
```ocaml
open Kirin.Html

let render name = html [] [ body [] [ h1 [] [ textf "Hello, %s!" name ] ] ]

let hello req = Kirin.page (render (Kirin.param "name" req))
```

**차이점:**
- 전처리기가 없습니다. 원소와 속성마다 함수가 있습니다. 속성 이름은 `a_class`처럼 `a_`로 시작합니다.
- HTML은 `string`이 아닌 타입입니다. 문자열은 `text`나 속성값으로만 들어가고, 거기서 이스케이프됩니다. `<%s! html %>`에 해당하는 것은 `raw html`입니다.
- 주소는 `Kirin.Url.path [ "users"; id ]`로 만듭니다. `id`에 `/`나 `..`이 있어도 다른 곳으로 가지 않습니다.
- 글에 빈칸을 둔 템플릿은 `Kirin.Template.parse_exn`으로 만듭니다.

## 미들웨어

### Dream
<!-- not checked: Dream -->
```ocaml
let my_middleware inner_handler req =
  Dream.log "Request: %s" (Dream.target req);
  inner_handler req

let () =
  Dream.run
  @@ my_middleware
  @@ Dream.router [...]
```

### Kirin
```ocaml
let my_middleware inner_handler req =
  Printf.printf "Request: %s\n" (Kirin.Request.path req);
  inner_handler req

let () =
  Kirin.start ~port:8080
  @@ my_middleware
  @@ Kirin.router routes
```

**차이점:** 거의 동일! `@@` 체이닝 그대로 사용

## 쿠키

### Dream
<!-- not checked: Dream -->
```ocaml
(* 읽기 *)
let session = Dream.cookie req "session" in

(* 쓰기 *)
Dream.set_cookie response req "session" "value"
```

### Kirin
```ocaml
(* 이름과 속성은 프로그램이 시작할 때 한 번 선언 *)
let theme = Kirin.Cookie.make ~max_age:3600 "theme"

(* 읽기 *)
let value = Kirin.cookie theme req

(* 쓰기 *)
Kirin.html "OK" |> Kirin.set_cookie theme "dark"

(* 지우기 *)
Kirin.html "OK" |> Kirin.delete_cookie theme
```

**차이점:** Dream은 쿠키를 암호화하는 것이 기본값이고, Kirin은 암호화하지 않습니다.
사용자가 바꾸면 안 되는 값은 `Kirin.Cookie.Signed`로 서명합니다. 서명한 값도 사용자가 읽을 수는 있습니다.

## WebSocket

### Dream
<!-- not checked: Dream -->
```ocaml
Dream.websocket (fun ws ->
  let%lwt msg = Dream.receive ws in
  match msg with
  | Some text -> Dream.send ws ("Echo: " ^ text)
  | None -> Lwt.return_unit)
```

### Kirin
```ocaml
fun req ->
  Kirin.Websocket.upgrade req (fun ws ->
    match Kirin.Websocket.receive ws with
    | Some (Text text) -> Kirin.Websocket.send ws (Text ("Echo: " ^ text))
    | Some (Binary _) | None -> ())
```

**차이점:**
- `let%lwt` 가 필요 없습니다.
- 텍스트와 바이너리는 타입으로 나뉩니다. Dream 의 `receive_fragment`·`send ~end_of_message` 처럼 조각을 다루는 함수는 없습니다. 메시지는 다 모인 뒤에 옵니다.
- 다른 호스트의 페이지는 기본으로 거절합니다. 허용할 페이지는 `~origins` 에 적습니다.

## Static 파일

### Dream
<!-- not checked: Dream -->
```ocaml
Dream.router [
  Dream.get "/static/**" (Dream.static "public/");
]
```

### Kirin
```ocaml
let assets = Kirin.Static.load_exn ~at:"/static" "public"

let () =
  Kirin.start
  @@ Kirin.static assets
  @@ Kirin.router [ Kirin.get "/" home ]
```

**차이점:**
- 라우트가 아니라 미들웨어입니다. 파일이 없으면 뒤에 있는 라우터가 답합니다.
- 폴더를 시작할 때 한 번 읽습니다. 개발할 때는 `Static.live` 를 쓰면 요청마다 디스크를 봅니다.
- `Kirin.Static.url assets "app.css"` 는 `/static/app.3f2a9c1d.css` 처럼 내용의 해시가 든 주소를 줍니다. 브라우저는 이 주소를 1년 동안 다시 묻지 않습니다.
- `ETag`, 304, 일부만 받기, gzip 이 들어 있습니다. zstd 나 brotli 는 `~codings` 로 더합니다.
- 로그인한 사람에게만 보여 줄 파일은 `Static.load_exn ~for_one_user:true` 로 읽습니다. 이 인자가 없으면 CDN 이 파일을 1년 동안 갖고 있으면서 주소를 아는 사람 모두에게 줍니다. `Auth.require` 는 그것을 막지만, 그 대신 브라우저도 파일을 보관하지 못해서 페이지마다 다시 받습니다.
- 파일 하나만 보여 줄 때는 `Kirin.get "/robots.txt" (Kirin.file "robots.txt")` 입니다.
- 한 페이지로 된 앱은 마지막 라우트에 `Kirin.get "/*" (Kirin.Static.page assets "index.html")` 를 둡니다.

## 폼 처리

### Dream
<!-- not checked: Dream -->
```ocaml
Dream.post "/submit" (fun req ->
  let%lwt form = Dream.form req in
  match form with
  | `Ok fields ->
    let name = List.assoc "name" fields in
    Dream.html ("Hello " ^ name)
  | _ -> Dream.empty `Bad_Request)
```

### Kirin
```ocaml
Kirin.post "/submit" (fun req ->
  match Kirin.form_body req with
  | Error e -> Kirin.text ~status:`Request_entity_too_large (Kirin.Urlencoded.error_message e)
  | Ok fields ->
    match List.assoc_opt "name" fields with
    | Some name -> Kirin.page (Kirin.Html.textf "Hello %s" name)
    | None -> Kirin.bad_request ())
```

## 세션

### Dream
<!-- not checked: Dream -->
```ocaml
let () =
  Dream.run
  @@ Dream.memory_sessions
  @@ Dream.router [
    Dream.post "/login" (fun req ->
      let%lwt () = Dream.invalidate_session req in
      let%lwt () = Dream.set_session_field req "user" "alice" in
      Dream.redirect req "/account");

    Dream.get "/account" (fun req ->
      match Dream.session_field req "user" with
      | Some user -> Dream.html (Dream.html_escape user)
      | None -> Dream.redirect req "/login");
  ]
```

### Kirin
```ocaml
(* dune 의 libraries 에 kirin.auth 를 더합니다 *)
open Kirin_auth

let logins =
  Session.create
    ~store:(Session_store.memory ())
    ~idle:(30 * 60)
    ~lifetime:(14 * 24 * 60 * 60)
    ~to_json:(fun user -> `String user)
    Kirin.Schema.(string ())
    "login"

let () =
  Kirin.start ~port:8080
  @@ Kirin.router [
    Kirin.post "/login" (fun req ->
      Session.start logins req "alice" (Kirin.redirect "/account"));

    Kirin.get "/account"
      (Auth.require ~login:"/login" (Session.check logins) (fun user _req ->
        Kirin.page (Kirin.Html.text user)));
  ]
```

**차이점:**
- 세션 미들웨어가 없습니다. 세션은 프로그램이 시작할 때 만드는 값이고, 로그인할 때 시작합니다. 읽기만 하는 방문자에게는 세션도 쿠키도 만들지 않습니다.
- 세션에 넣는 값은 앱이 정한 타입입니다. 이름으로 찾는 문자열 표가 아닙니다.
- 마지막에 넣은 `"login"` 은 이 세션을 어디에 쓰는지 적은 이름입니다. 저장소가 같으면 세션 종류마다 이름이 달라야 합니다. 그래야 한 종류의 ID 가 다른 종류로 통하지 않습니다.
- `Session.start` 는 늘 새 ID 를 만듭니다. `invalidate_session` 을 따로 부르지 않아도 됩니다.
- `idle` 과 `lifetime` 이 지나면 서버가 세션을 끝냅니다.
- `Dream.sql_sessions` 대신 `kirin-db` 패키지의 `Kirin_db.Session_store.create db` 를 씁니다. 표는 `Kirin_db.Session_store.migration` 이 만듭니다.
- 브라우저는 세션 쿠키를 HTTPS 로만 보냅니다. HTTPS 없이 개발할 때는 `~cookie:(Kirin.Cookie.make ~secure:false "session")` 을 넘깁니다.

## CSRF 보호

### Dream
<!-- not checked: Dream -->
```ocaml
Dream.router [
  Dream.get "/form" (fun req ->
    Dream.html (Printf.sprintf "<form method=\"post\">%s ...</form>" (Dream.csrf_tag req)));

  Dream.post "/form" (fun req ->
    match%lwt Dream.form req with
    | `Ok fields -> save fields
    | _ -> Dream.empty `Bad_Request);
]
```

### Kirin
```ocaml
let () =
  Kirin.start ~port:8080
  @@ Kirin.Cross_origin.protect
  @@ Kirin.router [
    Kirin.get "/form" (fun _req -> Kirin.html "<form method=\"post\"> ...</form>");
    Kirin.post "/form" (Kirin.validated_form fields save);
  ]
```

**차이점:**
- 폼에 토큰을 넣지 않습니다. 다른 사이트의 페이지가 보내게 한 요청을 브라우저가 붙이는 `Sec-Fetch-Site` 와 `Origin` 으로 알아보고 403 으로 거절합니다.
- GET 은 늘 통과합니다. GET 핸들러가 무언가를 바꾸면 안 됩니다.
- 서브도메인도 다른 사이트로 봅니다. 허용할 곳은 `~trusted` 에 적습니다.

## SQL (Dream + Caqti)

Kirin도 Caqti를 쓰지만 Lwt 대신 Eio로 실행합니다. 요청(request) 정의는 그대로 쓰고,
연결은 `kirin-db` 패키지의 `Kirin_db`가 관리합니다. [API 문서의 Database 장](./API.md#database)에 자세한 설명이 있습니다.

### Dream
<!-- not checked: Dream -->
```ocaml
let show_user req =
  let%lwt name = Dream.sql req (fun (module C) -> C.find_opt user_name 1) in
  Dream.html (Option.value name ~default:"?")

let () =
  Dream.run
  @@ Dream.sql_pool "postgresql://app@db.internal/shop"
  @@ Dream.router [ Dream.get "/" show_user ]
```

### Kirin
```ocaml
let show_user db _req =
  match Kirin_db.use db (fun (module C) -> C.find_opt user_name 1) with
  | Ok name -> Kirin.text (Option.value name ~default:"?")
  | Error error ->
    Kirin.Logger.error "%s" (Kirin_db.error_to_string error);
    Kirin.problem `Service_unavailable

let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  match Kirin_db.connect ~sw ~env "postgresql://app@db.internal/shop" with
  | Error error -> failwith (Kirin_db.error_to_string error)
  | Ok db -> Kirin.run ~sw ~env (Kirin.router [ Kirin.get "/" (show_user db) ])
```

## GraphQL

`kirin-graphql` 패키지의 `Kirin_graphql`이 맡습니다. 타입과 필드는 Dream에서 쓰던 모양 그대로 적습니다.
[API 문서의 GraphQL 장](./API.md#graphql)에 자세한 설명이 있습니다.

### Dream
<!-- not checked: Dream -->
```ocaml
let schema =
  Graphql_lwt.Schema.(schema [
    field "hello" ~typ:(non_null string) ~args:Arg.[]
      ~resolve:(fun _ () -> "world") ])

let () =
  Dream.run
  @@ Dream.router [
    Dream.any "/graphql" (Dream.graphql Lwt.return schema);
    Dream.get "/graphiql" (Dream.graphiql "/graphql");
  ]
```

### Kirin
```ocaml
let schema =
  Kirin_graphql.(schema [
    field "hello" ~typ:(non_null string) ~args:Arg.[]
      ~resolve:(fun _ () -> "world") ])

let () =
  Kirin.start
  @@ Kirin.router (Kirin_graphql.routes "/graphql" schema ~context:Fun.id)
```

**차이점:**
- `io_field`의 리졸버는 `result`를 바로 돌려줍니다. 실패는 문자열 대신 `error ~code:"NOT_FOUND" "..."`로 적습니다.
- 요청이 스키마에 맞는지 실행하기 전에 모두 확인합니다. 뒤쪽 필드가 틀린 mutation은 앞쪽 필드도 실행하지 않습니다.
- 구독(subscription)은 WebSocket이 아니라 Server-Sent Events로 보냅니다. 클라이언트에서는 `graphql-sse`를 씁니다.
- `Dream.graphiql`에 해당하는 함수는 없습니다. 화면이 필요하면 [GraphiQL 절](./API.md#graphiql)의 경로를 앱에 넣습니다.

## 응답 뒤에 할 일과 되풀이하는 일

### Dream

<!-- not checked: Dream -->
```ocaml
let sign_up request =
  let%lwt user = create_user request in
  Lwt.async (fun () -> send_welcome_mail user);
  Dream.redirect request "/welcome"

let rec keep_reading_scores () =
  let%lwt () = read_scores () in
  let%lwt () = Lwt_unix.sleep 600. in
  keep_reading_scores ()
```

### Kirin

```ocaml
let sign_up req =
  let user = create_user req in
  Kirin.Request.background req (fun () -> send_welcome_mail user);
  Kirin.redirect "/welcome"

let schedule =
  [ Kirin.Schedule.every 600. ~name:"read the scores" ~time_limit:60. read_scores ]
```

서버는 멈출 때 하던 일이 끝나기를 기다립니다. 실패는 로그에 남습니다. `schedule`을 서버와
함께 돌리는 방법은 [API 문서의 Background Work 장](./API.md#background-work)에 있습니다.

## API 문서 (OpenAPI)

Dream 에는 없는 기능입니다. 문서를 손으로 썼다면 라우트 선언으로 옮길 수 있습니다.
같은 선언이 요청을 검사하고 문서도 만들어서, 둘이 어긋나지 않습니다.

```ocaml
module Api = Kirin.Api

let show_user =
  Api.get "/users/:id" ~summary:"사용자 한 명"
    (Api.path Kirin.Schema.(field "id" (int ~minimum:1 ())))
    ~answers:[ Api.answer `OK user; Api.problem `Not_found ]
    (* id 는 이미 int 입니다. 숫자가 아니면 400 *)
    (fun id _req -> Kirin.json (user_to_json (find_user id)))

let routes = [ show_user; Kirin.get "/" home ]

let app =
  Kirin.router
    (Kirin.get "/openapi.json" (Api.document ~title:"사용자" ~version:"1" routes) :: routes)
```

`Kirin.get` 으로 만든 라우트와 섞어 써도 되고, 그런 라우트는 문서에 나오지 않습니다.
[API 문서의 OpenAPI 장](./API.md#openapi)에 자세한 설명이 있습니다.

## 다른 서버 부르기

Dream 에는 HTTP 클라이언트가 없어서 보통 `cohttp-lwt-unix` 를 같이 씁니다.
Kirin 에는 `kirin-client` 패키지가 있습니다.

### Dream
<!-- not checked: Dream -->
```ocaml
let%lwt response, body = Cohttp_lwt_unix.Client.get (Uri.of_string url) in
let%lwt body = Cohttp_lwt.Body.to_string body in
...
```

### Kirin
```ocaml
(* 프로그램에 하나. `sw` 가 끝나면 연결도 닫힙니다. *)
let client = Kirin_client.create ~sw ~env ()

match Kirin_client.get client url with
| Ok { status = `OK; body; _ } -> use body
| Ok { status; _ } -> refused status       (* 404, 500 도 응답입니다 *)
| Error error -> no_response error
```

**차이점:** 시간 제한이 처음부터 있습니다. 응답을 다 받기까지 20초이고, `~limits` 로 바꿉니다.
리다이렉트는 `~redirects:5` 라고 적어야 따라갑니다.

## 테스트

### Dream
<!-- not checked: Dream -->
```ocaml
let response = Dream.test app (Dream.request ~target:"/users/7" "") in
assert (Dream.status response = `OK)
```

### Kirin
```ocaml
let answer = Kirin.Server.answer app (Kirin.Request.make `GET "/users/7") in
assert (Kirin.Response.status_code answer = 200)
```

**차이점:** 핸들러가 기다리는 일이 없으면 이벤트 루프도 필요 없습니다. 핸들러가 예외를 던지면
클라이언트가 받을 500 응답이 나옵니다.

요청이 여러 번 이어지는 테스트에는 `kirin-testing` 이 있습니다. 핸들러가 메모리 안의 네트워크에서
서버가 되고, `kirin-client` 가 그 서버에 묻습니다. 서버와 클라이언트는 실제로 쓰는 것 그대로이고,
네트워크와 시계만 테스트용입니다. 그래서 쿠키, 시간 제한, 스트림, WebSocket 도 테스트할 수 있습니다.

<!-- with
module My_app : sig val routes : client:Kirin_client.t -> Kirin.handler end
-->
```ocaml
module Client = Kirin_client
module T = Kirin_testing

let a_login () =
  T.run @@ fun t ->
  T.serve t "https://accounts.example" fake_accounts;          (* 다른 서버는 테스트가 흉내 냅니다 *)
  T.serve t "http://localhost" (My_app.routes ~client:(T.client t));
  let ann = T.visitor t in                                     (* 쿠키를 간직합니다 *)
  let fields = Client.form [ "name", "ann" ] in
  let page = T.ok (Client.post ann "http://localhost/login" ~body:fields ~redirects:1) in
  assert (page.body = "Hello, ann");
  T.sleep t (31. *. 86_400.);                                  (* 한 달이 바로 지나갑니다 *)
  let page = T.ok (Client.get ann "http://localhost/") in
  assert (page.status = `See_other)
```

자세한 설명은 [API 문서의 Testing 장](./API.md#testing)에 있습니다.

## 마이그레이션 체크리스트

- [ ] `dream` → `kirin` 의존성 변경, 필요하면 `kirin-tls`·`kirin-db` 등 추가
- [ ] `Dream.run` → `Kirin.start ~port:N`
- [ ] `Dream.param req "x"` → `Kirin.param "x" req`
- [ ] `let%lwt` 제거 (전부!)
- [ ] `Lwt.return` → 그냥 값 반환
- [ ] `>>=`, `>|=` 연산자 제거
- [ ] JSON 응답을 `Yojson.Safe.t`로 변경
- [ ] 쿠키 API 변경
- [ ] 세션 미들웨어 → `Kirin_auth.Session`
- [ ] 폼의 `csrf_tag` 제거, `Kirin.Cross_origin.protect` 추가
- [ ] WebSocket API 변경
- [ ] DB 레이어 재검토 (Lwt → Eio)
- [ ] `Dream.graphql` → `Kirin_graphql.routes`, 구독하는 클라이언트는 `graphql-sse`로
- [ ] `Lwt.async` → `Kirin.Request.background`, 되풀이하는 일은 `Kirin.Schedule`
- [ ] `cohttp-lwt-unix` 클라이언트 → `kirin-client`
- [ ] `Dream.test` → `Kirin.Server.answer`, 요청이 이어지는 테스트는 `kirin-testing`

## 점진적 마이그레이션

한번에 전환이 어려우면:

1. **새 엔드포인트만 Kirin으로** - 기존 Dream 서버와 별도 포트
2. **Nginx 리버스 프록시**로 라우팅 분기
3. **점진적으로 이전** 후 Dream 서버 종료

## 도움이 필요하면

- GitHub Issues: https://github.com/jeong-sik/kirin/issues
- Examples: `examples/` 디렉토리 참고
