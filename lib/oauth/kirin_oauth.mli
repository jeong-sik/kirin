(** Logins and rights that somebody else vouches for.

    - {!Oauth2}: logging in with an account at another site;
    - {!Jwt}: signed claims that another program can rely on.

    Sessions, checks in front of handlers and passwords need none of this. They are in the
    library [kirin.auth] of the package [kirin].

    @since 3.0.0
    @status stable *)

module Oauth2 = Oauth2
module Jwt = Jwt
