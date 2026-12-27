(** Who sends a request, and whether they may.

    The library [kirin.auth]:

    - {!Session}: what the server knows about a visitor from one request to the
      next, with {!Session_store} for where it is kept;
    - {!Auth}: checks in front of handlers, for sessions, tokens and API keys;
    - {!Password}: hashes of passwords.

    Two more parts are packages of their own: [kirin-oauth], for logins at another site and
    JSON Web Tokens, and [kirin-db], which can keep the sessions in a table.

    {!Kirin.Cross_origin} keeps forged requests out, and {!Kirin.Signed} signs a
    value for a link.

    @since 1.0.0
    @status stable *)

module Auth = Auth
module Session = Session
module Session_store = Session_store
module Password = Password
