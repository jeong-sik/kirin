let blocks : (unit -> unit) list =
  [ Block_api_redirects._block;
    Block_api_signed._block;
    Block_api_other_sites._block;
    Block_api_sessions._block;
    Block_api_messages._block;
    Block_api_remember_me._block;
    Block_api_stores._block;
    Block_api_access_1_3._block;
    Block_api_jwt._block;
    Block_api_oauth._block;
    Block_readme_sessions._block;
    Block_dream_sessions._block;
    Block_dream_csrf._block;
    Block_breaking_signed._block;
    Block_breaking_session._block;
    Block_breaking_cross_origin._block;
    Block_breaking_auth._block;
    Block_breaking_jwt._block;
    Block_breaking_oauth._block;
    Block_auth_mli._block;
    Block_session_mli._block;
    Block_session_mli_cart._block;
    Block_session_mli_messages._block;
    Block_jwt_mli._block;
    Block_oauth2_mli_kakao._block;
    Block_oauth2_mli._block;
    Block_signed_mli._block;
    Block_cross_origin_mli._block ]

let () = Printf.printf "%d blocks of the documents compile\n" (List.length blocks)
