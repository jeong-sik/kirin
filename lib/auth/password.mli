(** Passwords stored as PBKDF2-HMAC-SHA256 hashes (RFC 8018), each with its
    own salt.

    A hash is slow to compute on purpose: that is what an attacker with a copy
    of the database pays for every guess. {!hash} and {!verify} do this work on
    a pool of other domains and wait for it, so the domain that calls them goes
    on serving its other requests. One pool is enough for an app, and all its
    domains may share it.

    [Kirin.start] starts Eio itself and gives the app nothing to make a pool
    with. An app with passwords starts Eio and serves with [Kirin.run], which
    serves from one domain:

    {[
      let () =
        Eio_main.run @@ fun env ->
        Eio.Switch.run @@ fun sw ->
        let pool =
          Eio.Executor_pool.create ~sw ~domain_count:2 (Eio.Stdenv.domain_mgr env)
        in
        Kirin.run ~sw ~env (routes ~pool)
    ]}

    To serve from several domains, as [Kirin.start] does, run
    {!Kirin.Server.serve} in each of them on one socket. [Logger.start] and
    [set_fs] keep log output and file access from blocking a domain;
    [Kirin.start] calls them too:

    {[
      let () =
        Eio_main.run @@ fun env ->
        Eio.Switch.run @@ fun sw ->
        Kirin.Logger.start sw;
        Kirin.Fs_compat.set_fs (Eio.Stdenv.fs env);
        let domains = Eio.Stdenv.domain_mgr env in
        let handler = routes ~pool:(Eio.Executor_pool.create ~sw ~domain_count:2 domains) in
        let socket =
          Eio.Net.listen ~sw ~backlog:128 ~reuse_addr:true (Eio.Stdenv.net env)
            (`Tcp (Eio.Net.Ipaddr.V4.any, 8000))
        in
        let serve () = Kirin.Server.serve ~env ~socket handler in
        let elsewhere () = Eio.Domain_manager.run domains serve in
        Eio.Fiber.all [ serve; elsewhere; elsewhere; elsewhere ]
    ]}

    A login checks the password, and replaces a stored hash that is out of
    date. Only a login can do that, because the password is not known at any
    other time:

    {[
      let log_in ~pool user password =
        match Password.verify ~pool password user.password_hash with
        | Ok true ->
          if Password.needs_rehash user.password_hash then
            save_password_hash user (Password.hash ~pool password);
          welcome user
        | Ok false -> wrong_password ()
        | Error (`Malformed_hash | `Too_many_iterations _) -> ask_for_a_new_password user
    ]}

    A caller that is cancelled, for example by the request timeout, does not
    wait any longer. A computation that no worker has started yet is dropped.
    One that has started runs to its end on the pool, and its result is
    dropped.

    A job on the pool must not call {!hash} or {!verify} with the same pool. It
    would wait for a free worker while it keeps one busy, and with one worker it
    never ends. *)

val default_iterations : int
(** 600,000, which OWASP recommends for PBKDF2-HMAC-SHA256. *)

val max_iterations : int
(** 10,000,000: the most that {!hash} uses and {!verify} accepts, so that a
    damaged row in the database cannot keep a core busy for hours. *)

val hash : pool:Eio.Executor_pool.t -> ?iterations:int -> string -> string
(** [hash ~pool password] is a text to store: the PHC string
    [$pbkdf2-sha256$i=600000,l=32$salt$hash], with salt and hash in Base64
    without padding. The salt is new for every call.
    @raise Invalid_argument unless [iterations] is between 1 and
    {!max_iterations}. *)

val verify :
  pool:Eio.Executor_pool.t ->
  string ->
  string ->
  (bool, [ `Malformed_hash | `Too_many_iterations of int ]) result
(** [verify ~pool password stored] tells whether [stored] is a hash of
    [password]. What that costs depends on the iterations that [stored] names,
    not on the length of the password.
    - [Error `Malformed_hash]: [stored] is no hash in a format that this module
      reads, for example because the database column cut it.
    - [Error (`Too_many_iterations n)]: [stored] asks for more than
      {!max_iterations}.

    Hashes that Kirin stored before 3.0, [$pbkdf2-sha256$600000$salt$hash] with
    salt and hash in hexadecimal, are read as well. *)

val needs_rehash : ?iterations:int -> string -> bool
(** [needs_rehash stored] is [true] if [stored] was written by Kirin before
    3.0, uses fewer iterations than [iterations] (default
    {!default_iterations}), or is a text that {!verify} answers with an
    error. *)

val pbkdf2 :
  password:string -> salt:string -> iterations:int -> dk_len:int -> string
(** PBKDF2 with HMAC-SHA256: a key of [dk_len] bytes. It computes on the
    calling domain, where no other fiber runs until it is done.
    @raise Invalid_argument if [iterations] or [dk_len] is not positive, or if
    [dk_len] is above the limit of RFC 8018, (2{^32} - 1) * 32. *)

type strength = Weak | Fair | Good | Strong

val check_strength : string -> strength
val strength_to_string : strength -> string
