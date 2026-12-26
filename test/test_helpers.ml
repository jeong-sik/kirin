(** Shared test helpers for Kirin test suite *)

open Alcotest

(** Convert response body to string for testing *)
let response_body_to_string body =
  match body with
  | Kirin.Response.String s -> s
  | Kirin.Response.(Stream _ | Upgrade _ | Problem _) -> "<stream>"

(** Construct a test request with optional peer, method, headers, and body *)
let make_test_request ?peer ?(meth = `GET) ?headers ?body path =
  Kirin.Request.make ?peer ?headers ?body meth path

(** Check if [needle] is a substring of [haystack] *)
let string_contains haystack needle =
  let needle_len = String.length needle in
  let haystack_len = String.length haystack in
  if needle_len > haystack_len then false
  else
    let rec check i =
      if i > haystack_len - needle_len then false
      else if String.sub haystack i needle_len = needle then true
      else check (i + 1)
    in
    check 0

(** Run a test function inside the Eio runtime.

    Sets the global [Time_compat] clock from [Eio.Stdenv.clock env] so any
    [Kirin.Time_compat.sleep] / [.now] call inside the test resolves. Without
    this, tests that exercise TTL / sleep paths (Cache, Metrics histogram
    time, ...) fail with `Time_compat: clock not initialized` because
    [set_clock] is normally only called inside [Kirin.run], which the test
    runner never invokes. *)
let with_eio f () = Eio_main.run @@ fun env ->
  Kirin.Time_compat.set_clock (Eio.Stdenv.clock env);
  f ()

(** Alcotest re-exports for convenience *)
let test_case = test_case
let check = check
let fail = fail
let check_raises = check_raises
