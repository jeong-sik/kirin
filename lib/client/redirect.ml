let redirected (message : Message.t) (status : Http.Status.t) =
  match status, message.meth with
  | `See_other, `HEAD -> Some message
  | `See_other, _ | (`Moved_permanently | `Found), `POST -> Some (Message.as_get message)
  | (`Moved_permanently | `Found | `Temporary_redirect | `Permanent_redirect), _ -> Some message
  | _ -> None

let is_safer_than (a : Url.t) (b : Url.t) =
  match a.scheme, b.scheme with
  | `Https, `Http -> false
  | `Https, `Https | `Http, (`Http | `Https) -> false

let only_reads (message : Message.t) =
  match message.meth with
  | `GET | `HEAD -> Option.is_none message.content
  | `POST | `PUT | `PATCH | `DELETE | `OPTIONS | `TRACE | `CONNECT | `Other _ -> false

let next (message : Message.t) (response : _ Response.t) =
  match redirected message response.status, Http.Header.get_multi response.headers "location" with
  | None, _ | Some _, ([] | _ :: _ :: _) -> None
  | Some next, [ location ] -> (
    match Url.resolve message.url location with
    | Error _ -> None
    | Ok url ->
      if Url.same_origin message.url url then Some (Message.moved next url)
      else if only_reads next && not (is_safer_than message.url url) then
        Some (Message.moved_away next url)
      else None)
