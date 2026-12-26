(** Cache-Control: its values, and the policy for a group of routes. *)

open Alcotest
module Cache_control = Kirin.Cache_control
module Response = Kirin.Response

let test_values () =
  let is expected policy = check string expected expected (Cache_control.to_string policy) in
  is "no-store" Cache_control.no_store;
  is "no-cache" Cache_control.no_cache;
  is "private, no-cache" Cache_control.private_no_cache;
  is "private, max-age=60" (Cache_control.private_ 60);
  is "private, max-age=60, stale-while-revalidate=5"
    (Cache_control.private_ ~stale_while_revalidate:5 60);
  is "public, max-age=0" (Cache_control.public 0);
  is "public, max-age=60, s-maxage=600, stale-while-revalidate=5"
    (Cache_control.public ~s_maxage:600 ~stale_while_revalidate:5 60);
  is "public, max-age=31536000, immutable" Cache_control.immutable

let test_negative_times () =
  let refused what policy =
    match policy () with
    | (_ : Cache_control.t) -> failf "%s: accepted" what
    | exception Invalid_argument _ -> ()
  in
  refused "public" (fun () -> Cache_control.public (-1));
  refused "s-maxage" (fun () -> Cache_control.public ~s_maxage:(-1) 60);
  refused "private" (fun () -> Cache_control.private_ (-1));
  refused "stale-while-revalidate" (fun () ->
    Cache_control.private_ ~stale_while_revalidate:(-1) 60)

let policies response = Http.Header.get_multi (Response.headers response) "cache-control"

let test_set () =
  Kirin.text "" |> Kirin.set_header "Cache-Control" "no-store"
  |> Cache_control.(set (private_ 60))
  |> policies
  |> check (list string) "the new one alone" [ "private, max-age=60" ]

let test_for_one_user () =
  let is expected policy =
    check string expected expected (Cache_control.to_string (Cache_control.for_one_user policy))
  in
  is "private, max-age=60, stale-while-revalidate=5"
    (Cache_control.public ~s_maxage:600 ~stale_while_revalidate:5 60);
  is "private, max-age=31536000, immutable" Cache_control.immutable;
  is "private, no-cache" Cache_control.no_cache;
  is "private, max-age=7" (Cache_control.private_ 7);
  is "no-store" Cache_control.no_store

(* What an answer of the handler has when it leaves the group. *)
let after ?(meth = `GET) ?(policy = Cache_control.public 60) response =
  policies (Kirin.cache_control policy (fun _ -> response) (Kirin.Request.make meth "/"))

let public = "public, max-age=60"

let test_successful_answers () =
  let gets expected what response = check (list string) what expected (after response) in
  gets [ public ] "200" (Kirin.text "a");
  gets [ public ] "204" (Kirin.empty `No_content);
  gets [ public ] "304" (Kirin.empty `Not_modified);
  gets [ "no-cache" ] "a policy of the handler stays"
    (Cache_control.(set no_cache) (Kirin.text "a"));
  check (list string) "HEAD" [ public ] (after ~meth:`HEAD (Kirin.text "a"))

let test_errors_are_not_kept () =
  let gets expected what response = check (list string) what expected (after response) in
  gets [ "no-store" ] "404" (Kirin.empty `Not_found);
  gets [ "no-store" ] "a problem" (Kirin.not_found ());
  gets [ "no-store" ] "500" (Kirin.empty `Internal_server_error);
  gets [ "public, max-age=5" ] "an error with a policy"
    (Cache_control.(set (public 5)) (Kirin.not_found ()));
  gets [] "303" (Kirin.redirect "/");
  gets [] "308" (Kirin.redirect ~status:`Permanent_redirect "/")

(* The application makes a page out of the exception, and does not say how long it may be kept. Of a 404
   a cache may guess that (RFC 9111, 4.2.2). *)
let test_failure () =
  let on_exception _ _ _ = Kirin.text ~status:`Not_found "There is no such post." in
  let app =
    Kirin.cache_control (Cache_control.public 60)
    @@ Kirin.router ~on_exception [ Kirin.get "/" (fun _ -> raise Not_found) ]
  in
  let response = Kirin.Server.answer app (Kirin.Request.make `GET "/") in
  check (pair int (list string)) "a 404 for nobody" (404, [ "no-store" ])
    (Response.status_code response, policies response)

let test_other_methods () =
  let gets_nothing meth what = check (list string) what [] (after ~meth (Kirin.text "a")) in
  gets_nothing `POST "POST";
  gets_nothing `PUT "PUT";
  gets_nothing `DELETE "DELETE"

(* A cache between the server and the browsers would give the cookie of one user
   to the others. *)
let test_cookies () =
  let with_cookie policy =
    after ~policy (Kirin.text "a" |> Kirin.add_header "Set-Cookie" "session=1")
  in
  let is expected policy = check (list string) expected [ expected ] (with_cookie policy) in
  is "private, max-age=60" (Cache_control.public 60);
  is "private, max-age=60, stale-while-revalidate=5"
    (Cache_control.public ~s_maxage:600 ~stale_while_revalidate:5 60);
  is "private, no-cache" Cache_control.no_cache;
  is "private, max-age=31536000, immutable" Cache_control.immutable;
  is "private, max-age=7" (Cache_control.private_ 7);
  is "no-store" Cache_control.no_store

let () =
  let case name test = test_case name `Quick test in
  run "Cache-Control"
    [
      ( "values",
        [
          case "text" test_values;
          case "negative times" test_negative_times;
          case "set replaces" test_set;
          case "for one user" test_for_one_user;
        ] );
      ( "middleware",
        [
          case "answers that succeed" test_successful_answers;
          case "errors and redirects" test_errors_are_not_kept;
          case "a handler that raises" test_failure;
          case "other methods" test_other_methods;
          case "answers with a cookie are for one user" test_cookies;
        ] );
    ]
