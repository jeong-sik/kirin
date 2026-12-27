(** A page to try the server out. GraphiQL and what it needs come from esm.sh, as in its own
    example (https://github.com/graphql/graphiql/tree/main/examples/graphiql-cdn), and
    graphql-sse for subscriptions as well.

    The versions are exact. The hashes are those of the first file of each package, and that
    one names further files which have none. So the page runs what esm.sh sends. It does not
    belong on a site where people log in. *)

let page =
  {html|<!doctype html>
<html lang="en">
  <head>
    <meta charset="UTF-8" />
    <title>GraphiQL</title>
    <style>
      body { margin: 0 }
      #graphiql { height: 100dvh }
    </style>
    <link
      rel="stylesheet"
      href="https://esm.sh/graphiql@6.1.1/dist/style.css"
      integrity="sha384-KeDMfSVZVFRaeCTJ2NGVrOSVIgBXIUJWe9z7Q4A5/OmFnxL+vBmc9TVpxuGxw1YC"
      crossorigin="anonymous"
    />
    <script type="importmap">
      {
        "imports": {
          "react": "https://esm.sh/react@19.3.1",
          "react/": "https://esm.sh/react@19.3.1/",
          "react-dom": "https://esm.sh/react-dom@19.3.1",
          "react-dom/": "https://esm.sh/react-dom@19.3.1/",
          "graphiql": "https://esm.sh/graphiql@6.1.1?standalone&external=react,react-dom,@graphiql/react,graphql",
          "graphiql/": "https://esm.sh/graphiql@6.1.1/",
          "graphiql/setup-workers/esm.sh": "https://esm.sh/graphiql@6.1.1/setup-workers/esm.sh?deps=@graphiql/react@1.2.0",
          "@graphiql/react": "https://esm.sh/@graphiql/react@1.2.0?standalone&external=react,react-dom,graphql,@graphiql/toolkit,@emotion/is-prop-valid",
          "@graphiql/toolkit": "https://esm.sh/@graphiql/toolkit@1.1.0?standalone&external=graphql",
          "graphql": "https://esm.sh/graphql@17.1.0",
          "graphql-sse": "https://esm.sh/graphql-sse@2.6.4?standalone&external=graphql",
          "@emotion/is-prop-valid": "data:text/javascript,"
        },
        "integrity": {
          "https://esm.sh/react@19.3.1": "sha384-ut1U+oIs0ClaOE7uF1+DZAaHVvYvEJZME3mUuqn95yVqQ70a+8u2LN2LD37JgJkO",
          "https://esm.sh/react-dom@19.3.1": "sha384-FKbbSw/nINZRM0ej/iwjfXbJeAZMJdBKqKmn/I+aIM4Io5qupmM8sZJxaJZDO0sv",
          "https://esm.sh/graphiql@6.1.1": "sha384-/2C7E3/C++kYsA6vHawDqLYlw8XnwEZJ6X7d8dOLWGvQn41iZ1Nn/vh3d527scUD",
          "https://esm.sh/graphiql@6.1.1/setup-workers/esm.sh?deps=@graphiql/react@1.2.0": "sha384-Vxg1hc23NywQRYe75CodXIj6iQUgB3UNNbHovpMO/uzw7MTl7ojpXobF6vbpOgx1",
          "https://esm.sh/graphiql@6.1.1?standalone&external=react,react-dom,@graphiql/react,graphql": "sha384-OS+OmqlGoUMyKn0qzN64tmFbX6ALv7melbK79cLHk3KOvY3p+uXLztEkr4GfwB5W",
          "https://esm.sh/@graphiql/react@1.2.0?standalone&external=react,react-dom,graphql,@graphiql/toolkit,@emotion/is-prop-valid": "sha384-mjfCvhesZzz5gzjXdl1z1+9exqoNJfOMjZfbGgc/ZH9oUk8ay611bp9a8ZM7t+PW",
          "https://esm.sh/@graphiql/toolkit@1.1.0?standalone&external=graphql": "sha384-VQouv7Jbhr/7v7hfQat/YlQ7CpyT9La1S8lVwaAdeNIqXIxikDNmScAaPyFBlodE",
          "https://esm.sh/graphql@17.1.0": "sha384-hdUYl3n29QjYvHsW+Ytx5SmSpSVSoLFp2IN/zVmKJCSWHtHWJuoxez3Az1mFbBTC",
          "https://esm.sh/graphql-sse@2.6.4?standalone&external=graphql": "sha384-z89hLGMeDn6uB7SLUeUt0kl2o2ZxE7XlYMXtH+05Y6RG1zXxvEWSQAENy10M63Dc"
        }
      }
    </script>
    <script type="module">
      import React from 'react';
      import ReactDOM from 'react-dom/client';
      import { GraphiQL } from 'graphiql';
      import { createTransport } from '@graphiql/toolkit';
      import { createClient } from 'graphql-sse';
      import 'graphiql/setup-workers/esm.sh';

      const url = '/graphql';
      const transport = createTransport({ url, subscriptionClient: createClient({ url }) });
      const root = ReactDOM.createRoot(document.getElementById('graphiql'));
      root.render(React.createElement(GraphiQL, { transport }));
    </script>
  </head>
  <body>
    <div id="graphiql">Loading</div>
  </body>
</html>|html}
