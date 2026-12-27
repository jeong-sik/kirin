(* with module Client = Kirin_client *)
(** An HTTP client: HTTP/1.1, and TLS for [https] URLs.

    {[
      module Client = Kirin_client

      let () =
        Eio_main.run @@ fun env ->
        Eio.Switch.run @@ fun sw ->
        let client = Client.create ~sw ~env () in
        match Client.get client "https://api.example.com/users/1" with
        | Ok { status = `OK; body; _ } -> print_endline body
        | Ok { status; _ } -> prerr_endline (Http.Status.to_string status)
        | Error error -> prerr_endline (Client.Error.to_string error)
    ]}

    A program needs one client. It may be used by many fibers at the same time, in every
    domain. Connections stay open for the requests that follow: up to 8 idle ones for each
    server and 64 in all, for 30 seconds. How many are in use has no limit. Fibers in the
    domain of the client open them and look after them, so a request of another domain
    waits while something computes there.

    Every wait of a request has an end, see {!Limits}. A request that is cancelled closes
    its connection, unless the response was complete already. *)

module Url = Url
module Limits = Limits
module Error = Error
module Trust = Trust
module Address = Address
module Network = Network

(** {1 The client} *)

type t

(** [create ~sw ~env ()] is a client whose connections live in [sw]. When [sw] ends,
    requests that are still running return the error [Client_closed].

    The operating system looks up the names of hosts, each in a thread that nothing can
    stop. Requests that want the same name at the same time wait for one look-up. At most 64
    names are looked up at the same time, in all clients together, and the next one waits in
    line. A request does not wait longer for all this than its limits say, but the end of
    [sw] waits for the threads.

    @param limits for every request that does not bring its own.
    @param trust who may vouch for [https] servers (default: {!Trust.system}).
    @param allow is asked about each address before a connection to it is opened, when
    the name of the host has been looked up. A program that opens URLs of its users
    gives {!Address.is_public} here.
    @param network another way to the servers than the operating system has.
    @param random chooses a part of the pauses before another try: [random limit] is a number
    between 0 and [limit]. Every domain that uses the client calls it. By default nobody
    knows the numbers before. *)
val create :
  sw:Eio.Switch.t ->
  env:
    < net : _ Eio.Net.t ;
      clock : _ Eio.Time.clock ;
      mono_clock : _ Eio.Time.Mono.t ;
      .. > ->
  ?limits:Limits.t ->
  ?trust:Trust.t ->
  ?allow:(Eio.Net.Ipaddr.v4v6 -> bool) ->
  ?network:Network.t ->
  ?random:(float -> float) ->
  unit ->
  t

(** {1 Requests} *)

type 'body response = 'body Response.t = {
  status : Http.Status.t;
  headers : Http.Header.t;
  url : Url.t;  (** Where it came from, which redirects may have changed. *)
  body : 'body;
}

(** What a request carries. *)
type content = Message.content = {
  content_type : string;
  bytes : string;
}

val json : Yojson.Safe.t -> content

(** [form fields] is what a form without files sends, written by {!Url.encode_fields}. *)
val form : (string * string) list -> content

(** [request client meth url] sends a request, and is the response with its whole body.
    A status such as 404 or 500 is a response, and no error.

    @param query is added to the query of [url], percent-encoded.
    @param headers are sent as they are. [Host], [Content-Length], [Transfer-Encoding]
    and [Connection] are for the client to write, and [User-Agent] is [kirin] unless it is
    among them. No compressed body is asked for: a program that does so with
    [Accept-Encoding] gets the bytes as the server sends them.
    @param limits instead of the ones of the client.

    @param redirects how many redirects to follow (default: 0). Without it a redirect is
    a response like any other: the server of an API that sends one is often not the one
    that was meant, and the program can say so. What a redirect does to a request:
    - 303 makes a GET of it, and 301 and 302 make a GET of a POST. 307 and 308 change
      nothing.
    - To another scheme, host or port only a GET or HEAD without a body goes on, and of
      its header fields only [Accept], [Accept-Encoding], [Accept-Language] and
      [User-Agent]. The others may be a secret for the first server.
    - From [https] it never leads to [http].

    What cannot be followed under these rules is the response.

    @param retries how many more times to try (default: 0). By giving it the program says
    that the request may arrive more than once, whatever its method. Another try follows
    the statuses 429, 502, 503 and 504, and an error before the head of a response was
    complete: the host was not found, there was no connection, or it was lost. The pauses
    in between are half a second at first and twice as long each time, up to 30 seconds,
    less a part by chance; [Retry-After] makes them longer. A pause that does not fit into
    {!Limits.t.whole} is not made: the last response or error is returned at once.

    Without [retries] a request is sent again in one case only. A server closes an idle
    connection when it likes, also while the next request is on its way. If the
    connection had been used before and ended without a byte of a response, the request
    goes over a new one, once, when nothing of it had left or when its method says that
    twice is the same as once: GET, HEAD, OPTIONS, TRACE, PUT and DELETE (RFC 9110
    §9.2.2). *)
val request :
  ?limits:Limits.t ->
  ?redirects:int ->
  ?retries:int ->
  ?query:(string * string) list ->
  ?headers:(string * string) list ->
  ?body:content ->
  t ->
  Http.Method.t ->
  string ->
  (string response, Error.t) result

(** [get client url] is [request client `GET url]. *)
val get :
  ?limits:Limits.t ->
  ?redirects:int ->
  ?retries:int ->
  ?query:(string * string) list ->
  ?headers:(string * string) list ->
  t ->
  string ->
  (string response, Error.t) result

(** [post client url ~body] is [request client `POST url ~body]. *)
val post :
  ?limits:Limits.t ->
  ?redirects:int ->
  ?retries:int ->
  ?query:(string * string) list ->
  ?headers:(string * string) list ->
  t ->
  string ->
  body:content ->
  (string response, Error.t) result

(** {1 Responses that are long, or that take long} *)

(** The body of a response, while it arrives. *)
module Body : sig
  type t = Body.t

  (** [source t] is what arrives, once: another source of [t] goes on where this one
      has stopped. Reading raises {!Error.Failed} when the body ends too early, or when
      nothing comes for {!Limits.t.silence} seconds. After that, every read of [t] raises
      the same. *)
  val source : t -> Eio.Flow.source_ty Eio.Resource.t

  (** [to_string t] is all of it, if that is no more than {!Limits.t.body_size} bytes.
      It raises {!Error.Failed} otherwise, and in the cases of {!source}.
      @raise Invalid_argument if a part of it was read through {!source}. *)
  val to_string : t -> string

  (** [of_string text] is for the test of a function that reads a body. *)
  val of_string : string -> t
end

module Events = Events

(** [with_response client meth url fn] sends a request as {!request} does, and calls [fn]
    when the head of the response is there. The body is read by [fn], as far as it wants
    to:

    {[
      Client.with_response client `GET url (fun response ->
        match response.status with
        | `OK ->
          Eio.Path.with_open_out ~create:(`Or_truncate 0o600) file (fun file ->
            Eio.Flow.copy (Client.Body.source response.body) file);
          Ok ()
        | status -> Error status)
    ]}

    [Ok] has the result of [fn]. An {!Error.Failed} from the body of this response is
    returned as an [Error], and every other exception of [fn] passes through.

    {!Limits.t.whole} ends when [fn] is called: from then on only {!Limits.t.silence}
    counts. [fn] is called at most once, for the response that counts after redirects and
    further tries.

    [fn] runs in the domain of the caller, and only there can the body be read. The body
    ends with [fn]: to read it later raises [Invalid_argument], and a read of another fiber
    that still waits then does so, too. *)
val with_response :
  ?limits:Limits.t ->
  ?redirects:int ->
  ?retries:int ->
  ?query:(string * string) list ->
  ?headers:(string * string) list ->
  ?body:content ->
  t ->
  Http.Method.t ->
  string ->
  (Body.t response -> 'a) ->
  ('a, Error.t) result

(** {1 Cookies} *)

(** [with_cookies client] is [client] for one user of other servers. It keeps the cookies
    that they set, and sends them back as a browser does: only to the host or the domain
    that a cookie is for, below its path, until it expires, and a [Secure] one only over
    [https] or to this machine. It has none at first, and shares everything else with
    [client]:

    {[
      let ann = Client.with_cookies client in
      let fields = Client.form [ "name", "ann"; "password", password ] in
      match Client.post ann "https://forum.example.com/login" ~body:fields with
      | Ok _ -> Client.get ann "https://forum.example.com/messages"
      | Error error -> Error error
    ]}

    Every response counts, also a redirect that is followed, and each request gets the
    cookies for its own address. A [Cookie] among the [headers] of a request is sent
    instead of them.

    A request is like one for an address that somebody has typed: it carries the cookies
    whatever they say in [SameSite]. It is one of another site when a redirect between two
    sites has led to it, as in a login over another server, or when its [headers] say
    [Sec-Fetch-Site: cross-site]. Then, and for the redirects that follow, the cookies with
    [SameSite=Strict] stay here. Those with [SameSite=Lax] or without the attribute go along
    only when the method reads, such as GET, and the [headers] do not say in
    [Sec-Fetch-Mode] or [Sec-Fetch-Dest] that it is for a script or a frame.

    The cookies are in memory only. There is no list of domains such as [co.uk] in here,
    under which anybody can have a name: a server at [a.co.uk] can set a cookie that
    [b.co.uk] gets as well, and the two count as one site. So give servers that do not trust
    each other two clients. *)
val with_cookies : t -> t

(** [cookies client url] is the name and the value of each cookie that a request for [url]
    would carry now, such as [cookies ann response.url]. *)
val cookies : t -> Url.t -> (string * string) list

(** [keep_cookies client url headers] keeps the cookies of a response from [url] with these
    [headers]. [client] does so itself with every response that it gets. This is for the
    others, such as the one to the handshake of a WebSocket. *)
val keep_cookies : t -> Url.t -> Http.Header.t -> unit
