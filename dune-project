(lang dune 3.16)

(name kirin)

(version 3.0.0)

(generate_opam_files true)

(source
 (github jeong-sik/kirin))

(authors "Seungji Park <yousleepwhen@gmail.com>")

(maintainers "Seungji Park <yousleepwhen@gmail.com>")

(license MIT)

(documentation https://github.com/jeong-sik/kirin)

(package
 (name kirin)
 (synopsis "OCaml 5.x Eio-native web framework")
 (description
  "A handler is a function from a request to a response, without promises or monads.

- HTTP/1.1, HTTP/2, WebSockets and Server-Sent Events
- Routes, and typed input from JSON, forms and query strings
- Sessions, signed cookies, and checks in front of handlers
- Files, compression, caches and conditional requests
- Logs, metrics and traces
- MCP, for programs that work with language models

These parts need more libraries, so they are packages of their own: kirin-tls,
kirin-client, kirin-testing, kirin-oauth, kirin-db, kirin-postgresql, kirin-graphql,
kirin-grpc, kirin-webrtc and kirin-browser.")
 (depends
  (ocaml (>= "5.2"))
  dune-build-info
  (eio (>= "1.0"))
  (eio_main (>= "1.0"))
  (http (>= "6.0.0"))
  (yojson (>= "3.0"))
  (uri (>= "4.0"))
  (cstruct (>= "6.0"))
  (base64 (>= "3.4"))
  (digestif (>= "1.0"))
  (eqaf (>= "0.9"))
  (decompress (>= "1.5"))
  (bigstringaf (>= "0.9"))
  (logs (>= "0.7"))
  (lwt-dllist (>= "1.0"))
  (mtime (>= "2.0"))
  (hmap (>= "0.8"))
  (ws-direct-core (>= "0.3.0"))
  (bisect_ppx (and (>= "2.8") :with-dev-setup))
  (alcotest (and (>= "1.7.0") :with-test))
  (fmt :with-test)
  (qcheck-core (and (>= "0.90") :with-test))
  (qcheck-alcotest (and (>= "0.90") :with-test)))
 (tags
  (web eio http framework websocket sse templates)))

(package
 (name kirin-tls)
 (synopsis "HTTPS for Kirin")
 (description
  "Certificates from files, which are read again when they are renewed, and the encryption of connections for the servers and the HTTP client of Kirin.")
 (depends
  (ocaml (>= "5.2"))
  (kirin (= :version))
  (eio (>= "1.0"))
  (tls (>= "2.1.5"))
  (x509 (>= "1.2.0"))
  (ptime (>= "1.2.0"))
  (domain-name (>= "0.4.0"))
  (ipaddr (>= "5.0"))
  (mirage-crypto (>= "1.0"))
  (mirage-crypto-rng (>= "1.0"))
  (cstruct (>= "6.0"))))

(package
 (name kirin-client)
 (synopsis "An HTTP client for Eio")
 (description
  "Requests to other servers over HTTP and HTTPS: connections that are used again, a limit for every wait, redirects, event streams, and a check of the address before a connection is made.")
 (depends
  (ocaml (>= "5.2"))
  (kirin (= :version))
  (kirin-tls (= :version))
  (eio (>= "1.0"))
  (http (>= "6.0.0"))
  (yojson (>= "3.0"))
  (tls (>= "2.1.5"))
  (x509 (>= "1.2.0"))
  (ca-certs (>= "1.0.0"))
  (ptime (>= "1.2.0"))
  (domain-name (>= "0.4.0"))
  (ipaddr (>= "5.0"))
  (cstruct (>= "6.0"))))

(package
 (name kirin-testing)
 (synopsis "A network in memory for the tests of Kirin applications")
 (description
  "Handlers are servers on a network in memory, and kirin-client asks them, so a test sees what a user gets. The clock goes on when everybody waits: a test of a time limit takes no time.")
 (depends
  (ocaml (>= "5.2"))
  (kirin (= :version))
  (kirin-client (= :version))
  (kirin-tls (= :version))
  (eio (>= "1.0"))
  (http (>= "6.0.0"))
  (tls (>= "2.1.5"))
  (x509 (>= "1.2.0"))
  (ptime (>= "1.2.0"))
  (ipaddr (>= "5.0"))
  (mtime (>= "2.0"))
  (cstruct (>= "6.0"))
  (bigstringaf (>= "0.9"))
  (ws-direct-core (>= "0.3.0"))
  (alcotest (and (>= "1.7.0") :with-test))
  (fmt :with-test)
  (kirin-db (and (= :version) :with-test))
  (kirin-oauth (and (= :version) :with-test))
  (base64 :with-test)
  (caqti-driver-sqlite3 :with-test)
  (decompress :with-test)
  (domain-name :with-test)
  (eio_main :with-test)
  (mirage-crypto :with-test)
  (uri :with-test)
  (yojson :with-test)
  (qcheck-core (and (>= "0.90") :with-test))
  (qcheck-alcotest (and (>= "0.90") :with-test))))

(package
 (name kirin-oauth)
 (synopsis "Logins at other sites and JSON Web Tokens for Kirin")
 (description
  "Log in with an account at Google, Microsoft, GitHub, Discord or another provider of OpenID Connect or OAuth 2.0. Sign and verify JSON Web Tokens.")
 (depends
  (ocaml (>= "5.2"))
  (kirin (= :version))
  (eio (>= "1.0"))
  (yojson (>= "3.0"))
  (base64 (>= "3.4"))
  (digestif (>= "1.0"))
  (mirage-crypto-pk (>= "1.0"))
  (mirage-crypto-ec (>= "1.0"))
  (alcotest (and (>= "1.7.0") :with-test))
  (fmt :with-test)
  (bigstringaf :with-test)
  (decompress :with-test)
  (http :with-test)))

(package
 (name kirin-db)
 (synopsis "PostgreSQL and SQLite for Kirin")
 (description
  "Connections, transactions, time limits, migrations, and sessions in a table, through Caqti. The driver for the database is a package of its own: kirin-postgresql or caqti-driver-sqlite3.")
 (depends
  (ocaml (>= "5.2"))
  (kirin (= :version))
  (eio (>= "1.0"))
  (caqti (and (>= "2.2.4") (< "3.0")))
  (caqti-eio (and (>= "2.2.4") (< "3.0")))
  (digestif (>= "1.0"))
  (mtime (>= "2.0"))
  (uri (>= "4.0"))
  (alcotest (and (>= "1.7.0") :with-test))
  (fmt :with-test)
  (bigstringaf :with-test)
  (caqti-driver-postgresql :with-test)
  (caqti-driver-sqlite3 :with-test)
  (cstruct :with-test)
  (decompress :with-test)
  (eio_main :with-test)
  (http :with-test)
  (postgresql :with-test)
  (qcheck-core (and (>= "0.90") :with-test))
  (qcheck-alcotest (and (>= "0.90") :with-test))))

(package
 (name kirin-postgresql)
 (synopsis "The driver for PostgreSQL, and the codes of its errors")
 (description
  "Tells the errors of PostgreSQL apart, such as a duplicate key from a transaction that has to run again.")
 (depends
  (ocaml (>= "5.2"))
  (kirin-db (= :version))
  (caqti (and (>= "2.2.4") (< "3.0")))
  (caqti-driver-postgresql (and (>= "2.2.4") (< "3.0")))
  (alcotest (and (>= "1.7.0") :with-test))
  (kirin (and (= :version) :with-test))
  (caqti-driver-sqlite3 :with-test)
  (caqti-eio :with-test)
  (cstruct :with-test)
  (eio :with-test)
  (eio_main :with-test)
  (hmap :with-test)
  (mtime :with-test)
  (postgresql :with-test)
  (uri :with-test)))

(package
 (name kirin-graphql)
 (synopsis "GraphQL for Kirin")
 (description
  "A schema whose resolvers are functions, and the routes that answer queries, mutations and subscriptions as GraphQL over HTTP and graphql-sse describe it. Global ids and pages as Relay expects them.")
 (depends
  (ocaml (>= "5.2"))
  (kirin (= :version))
  (eio (>= "1.0"))
  (graphql_parser (>= "0.14.0"))
  (http (>= "6.0.0"))
  (yojson (>= "3.0"))
  (base64 (>= "3.4"))
  (alcotest (and (>= "1.7.0") :with-test))
  (fmt :with-test)
  (kirin-testing (and (= :version) :with-test))
  (bigstringaf :with-test)
  (decompress :with-test)
  (mtime :with-test)))

(package
 (name kirin-grpc)
 (synopsis "Services for gRPC beside a Kirin application")
 (description
  "A thin layer on top of grpc-direct, which has the server, the client and the interceptors.")
 (depends
  (ocaml (>= "5.2"))
  (kirin (= :version))
  (eio (>= "1.0"))
  (mtime (>= "2.0"))
  (grpc-direct (>= "0.2.6"))
  (grpc-direct-core (>= "0.2.6"))
  (alcotest (and (>= "1.7.0") :with-test))))

(package
 (name kirin-webrtc)
 (synopsis "An end of a WebRTC connection, for experiments")
 (description
  "Data channels on top of ocaml-webrtc. Browsers that look for each other need only Kirin.Signaling of the package kirin.")
 (depends
  (ocaml (>= "5.2"))
  (kirin (= :version))
  (ocaml-webrtc (>= "0.2.6"))
  (alcotest (and (>= "1.7.0") :with-test))
  (eio :with-test)
  (eio_main :with-test)))

(package
 (name kirin-browser)
 (synopsis "Requests, storage and events in a browser, for js_of_ocaml")
 (description
  "What a page written in OCaml needs of the browser.")
 (depends
  (ocaml (>= "5.2"))
  (js_of_ocaml (>= "6.0"))
  (js_of_ocaml-ppx (>= "6.0"))
  (yojson (>= "3.0"))))
