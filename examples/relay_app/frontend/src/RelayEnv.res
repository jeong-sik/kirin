// Bindings for the one browser fetch call this example makes.
type response
type init = {method: string, body: string, headers: Js.Dict.t<string>}
@val external fetch: (string, init) => promise<response> = "fetch"
@send external json: response => promise<Js.Json.t> = "json"
@get external ok: response => bool = "ok"
@get external statusText: response => string = "statusText"

let fetchQuery: RescriptRelay.Network.fetchFunctionPromise = async (
  operation,
  variables,
  _cacheConfig,
  _uploadables,
) => {
  let body = Js.Dict.fromArray([
    ("query", Js.Json.string(operation.text)),
    ("variables", variables),
  ])
  let resp = await fetch(
    "/graphql",
    {
      method: "POST",
      body: body->Js.Json.object_->Js.Json.stringify,
      headers: Js.Dict.fromArray([("content-type", "application/json")]),
    },
  )
  if resp->ok {
    await resp->json
  } else {
    Js.Exn.raiseError("GraphQL request failed: " ++ resp->statusText)
  }
}

let environment = RescriptRelay.Environment.make(
  ~network=RescriptRelay.Network.makePromiseBased(~fetchFunction=fetchQuery),
  ~store=RescriptRelay.Store.make(~source=RescriptRelay.RecordSource.make()),
)
