(* What a program reads from its environment. Each test uses variables of its own, because
   one that is set cannot be taken away again. *)

module Schema = Kirin.Schema
module Settings = Kirin.Settings

type settings = { port : int; database : string; debug : bool; hosts : string list }

(* The names begin with [prefix]. *)
let settings prefix =
  let names text = Ok (String.split_on_char ',' text) in
  Schema.(
    let+ port = field (prefix ^ "PORT") ~default:8000 (int ~minimum:1 ~maximum:65535 ())
    and+ database = field (prefix ^ "DATABASE_URL") (string ~min_length:1 ())
    and+ debug = field (prefix ^ "DEBUG") ~default:false bool
    and+ hosts = field (prefix ^ "HOSTS") ~default:[] (map names (string ())) in
    { port; database; debug; hosts })

let show { port; database; debug; hosts } =
  Printf.sprintf "%d %s %b [%s]" port database debug (String.concat "; " hosts)

let read prefix variables =
  List.iter (fun (name, value) -> Unix.putenv (prefix ^ name) value) variables;
  match Settings.from_environment (settings prefix) with
  | settings -> show settings
  | exception (Settings.Wrong _ as exn) -> Printexc.to_string exn

let check = Alcotest.(check string)

let all_of_them () =
  check "as they are set" "80 postgresql://kirin@db/app?options=a%3Db&x=y true [example.com; www.example.com]"
    (read "ALL_"
       [ "PORT", "80"; "DATABASE_URL", "postgresql://kirin@db/app?options=a%3Db&x=y"; "DEBUG", "yes";
         "HOSTS", "example.com,www.example.com" ])

let the_defaults () =
  check "nothing is set" "8000 db false []" (read "FEW_" [ "DATABASE_URL", "db" ]);
  check "set to nothing" "8000 db false []"
    (read "EMPTY_" [ "DATABASE_URL", "db"; "PORT", ""; "DEBUG", ""; "HOSTS", "" ])

let every_mistake () =
  check "all at once"
    "Settings in the environment are missing or wrong:\n\
    \  WRONG_PORT must be a whole number\n\
    \  WRONG_DATABASE_URL is required\n\
    \  WRONG_DEBUG must be true or false"
    (read "WRONG_" [ "PORT", "80a"; "DEBUG", "perhaps" ]);
  (* One of them may be a password. *)
  check "without the text that was there"
    "Settings in the environment are missing or wrong:\n  SECRET_PORT must be at most 65535\n\
    \  SECRET_DATABASE_URL must be UTF-8 text"
    (read "SECRET_" [ "PORT", "65536"; "DATABASE_URL", "hunter2\xff" ]);
  check "one that must not be empty"
    "Settings in the environment are missing or wrong:\n  BLANK_DATABASE_URL must be at least 1 characters"
    (read "BLANK_" [ "DATABASE_URL", "" ])

let () =
  let test name fn = Alcotest.test_case name `Quick fn in
  Alcotest.run "settings"
    [
      ( "from the environment",
        [ test "all of them" all_of_them;
          test "the defaults" the_defaults;
          test "every mistake" every_mistake ] );
    ]
