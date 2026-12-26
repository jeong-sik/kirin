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
  @@ Kirin.logger
  @@ Kirin.router [
    Kirin.get "/" (fun _ -> Kirin.html "Hello!");
  ]
```

**차이점:** `Dream.run` → `Kirin.start ~port:8080`

## 라우팅

### Dream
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
    Kirin.html ("User: " ^ id));

  Kirin.post "/users" (fun req ->
    let body = Kirin.Request.body req in  (* let%lwt 불필요 *)
    Kirin.json (`String body));
]
```

**차이점:**
- `Dream.param req "id"` → `Kirin.param "id" req` (인자 순서)
- `let%lwt body = ...` → `let body = ...` (Lwt 불필요)

## JSON 응답

### Dream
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
```ocaml
let%lwt body = Dream.body req in
let headers = Dream.all_headers req in
let method_ = Dream.method_ req in
let path = Dream.target req in
let query = Dream.query req "key" in
```

### Kirin
```ocaml
let body = Kirin.Request.body req in       (* 동기 *)
let headers = Kirin.Request.headers req in
let method_ = Kirin.Request.meth req in
let path = Kirin.Request.path req in
let query = Kirin.Request.query "key" req in
```

## Response 생성

### Dream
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
Kirin.empty ~status:`Not_found ()
```

## 미들웨어

### Dream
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
  @@ Kirin.router [...]
```

**차이점:** 거의 동일! `@@` 체이닝 그대로 사용

## 쿠키

### Dream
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
let value = Kirin.cookie theme req in

(* 쓰기 *)
Kirin.html "OK" |> Kirin.set_cookie theme "dark"

(* 지우기 *)
Kirin.html "OK" |> Kirin.delete_cookie theme
```

**차이점:** Dream은 쿠키를 암호화하는 것이 기본값이고, Kirin은 암호화하지 않습니다.
사용자가 바꾸면 안 되는 값은 `Kirin.Cookie.Signed`로 서명합니다. 서명한 값도 사용자가 읽을 수는 있습니다.

## WebSocket

### Dream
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
- `ETag`, 304, 일부만 받기, gzip 이 들어 있습니다.
- 로그인한 사람에게만 보여 줄 파일은 `Static.load_exn ~for_one_user:true` 로 읽습니다. 이 인자가 없으면 CDN 이 파일을 1년 동안 갖고 있으면서 주소를 아는 사람 모두에게 줍니다.
- 파일 하나만 보여 줄 때는 `Kirin.get "/robots.txt" (Kirin.file "robots.txt")` 입니다.
- 한 페이지로 된 앱은 마지막 라우트에 `Kirin.get "/*" (Kirin.Static.page assets "index.html")` 를 둡니다.

## 폼 처리

### Dream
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
    | Some name -> Kirin.html ("Hello " ^ Kirin.html_escape name)
    | None -> Kirin.bad_request ())
```

## CSRF 보호

### Dream
```ocaml
Dream.router [
  Dream.post "/submit" (fun req ->
    match%lwt Dream.form ~csrf:true req with
    | `Ok form -> ...
    | `Expired _ | `Wrong_session | `Invalid_token _ ->
        Dream.empty `Forbidden)
]
```

### Kirin
```ocaml
(* kirin.auth 모듈 사용 *)
Kirin.router [
  Kirin.post "/submit"
    (Kirin_auth.Csrf.protect (fun req ->
      let form = Kirin.Request.form req in
      ...));
]
```

## SQL (Dream + Caqti)

Kirin도 Caqti를 쓰지만 Lwt 대신 Eio로 실행합니다. 요청(request) 정의는 그대로 쓰고,
연결은 `Kirin.Db`가 관리합니다. [API 문서의 Database 장](./API.md#database)에 자세한 설명이 있습니다.

```ocaml
(* Dream *)
Dream.run @@ Dream.sql_pool "postgresql://app@db.internal/shop" @@ fun req ->
  let%lwt name = Dream.sql req (fun (module C) -> C.find_opt user_name 1) in
  ...

(* Kirin *)
match Kirin.Db.connect ~sw ~env "postgresql://app@db.internal/shop" with
| Error error -> failwith (Kirin.Db.error_to_string error)
| Ok db -> Kirin.run ~sw ~env (Kirin.router [ Kirin.get "/" (show_user db) ])

let show_user db _req =
  match Kirin.Db.use db (fun (module C) -> C.find_opt user_name 1) with
  ...
```

## 마이그레이션 체크리스트

- [ ] `dream` → `kirin` 의존성 변경
- [ ] `Dream.run` → `Kirin.start ~port:N`
- [ ] `Dream.param req "x"` → `Kirin.param "x" req`
- [ ] `let%lwt` 제거 (전부!)
- [ ] `Lwt.return` → 그냥 값 반환
- [ ] `>>=`, `>|=` 연산자 제거
- [ ] JSON 응답을 `Yojson.Safe.t`로 변경
- [ ] 쿠키 API 변경
- [ ] WebSocket API 변경
- [ ] DB 레이어 재검토 (Lwt → Eio)

## 점진적 마이그레이션

한번에 전환이 어려우면:

1. **새 엔드포인트만 Kirin으로** - 기존 Dream 서버와 별도 포트
2. **Nginx 리버스 프록시**로 라우팅 분기
3. **점진적으로 이전** 후 Dream 서버 종료

## 도움이 필요하면

- GitHub Issues: https://github.com/jeong-sik/kirin/issues
- Examples: `examples/` 디렉토리 참고
