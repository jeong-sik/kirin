# Kirin + Relay Example (ReScript)

This example demonstrates how to build a **Relay-compliant GraphQL Server** with Kirin and connect it to a **ReScript Relay** frontend.

## 1. Backend (Kirin)

The backend implements the Relay Server Specification:
- **Global Object Identification**: `to_global_id` / `from_global_id`, and the field
  `node(id: ID!)` that finds an object by its id
- **Connections**: Cursor-based pagination (`first`, `after`, `pageInfo`)

### Run Server

```bash
cd kirin
dune exec ./main.exe
# The server answers at http://localhost:9000/graphql
```

```bash
curl localhost:9000/graphql -H 'Content-Type: application/json' \
  -d '{"query": "{ users(first: 2) { edges { node { id name } } } }"}'
```

## 2. Frontend (ReScript + Relay)

`frontend/` uses ReScript 11, rescript-relay 3.0 and Vite.

```bash
cd frontend
npm install
npm run build   # relay compiler, then ReScript, then vite build
npm run dev     # Vite dev server; /graphql is proxied to localhost:9000
```

`rescript-relay` is pinned to `~3.0.1`. 3.1 and later need `react-relay`
18.2 or newer, and 4.x needs ReScript 12.

### Schema

`schema.graphql` is the server schema in SDL. The relay compiler reads it
through `relay.config.json`. When `kirin/main.ml` changes the schema,
regenerate the file from the running server:

```bash
npx get-graphql-schema http://localhost:9000/graphql > schema.graphql
```

### Query component

```rescript
/* src/App.res */
module Query = %relay(`
  query AppQuery($first: Int!) {
    users(first: $first) {
      edges {
        node {
          id
          name
        }
      }
    }
  }
`)

@react.component
let make = () => {
  let query = Query.use(~variables={first: 10})

  <ul>
    {query.users.edges
    ->Belt.Option.getWithDefault([])
    ->Belt.Array.map(edge => <li key=edge.node.id> {React.string(edge.node.name)} </li>)
    ->React.array}
  </ul>
}
```

This completes the **OCaml Sandwich**:
- **Backend**: OCaml (Kirin)
- **Frontend**: OCaml Semantics (ReScript)
- **Protocol**: Type-safe GraphQL Relay
