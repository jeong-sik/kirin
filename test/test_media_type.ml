(** Media types of files, and which of them gzip makes smaller. *)

open Alcotest
module Media_type = Kirin.Media_type

let type_of ?(table = Media_type.default) name = Media_type.of_name table name

let test_of_name () =
  let is expected name = check string name expected (type_of name) in
  is "text/html; charset=utf-8" "index.html";
  is "text/css; charset=utf-8" "css/site.min.css";
  is "text/javascript; charset=utf-8" "app.js";
  is "text/javascript; charset=utf-8" "app.mjs";
  is "application/json" "data.json";
  is "application/manifest+json" "site.webmanifest";
  is "application/wasm" "app.wasm";
  is "image/svg+xml" "logo.svg";
  is "image/png" "LOGO.PNG";
  is "font/woff" "text.woff";
  is "font/woff2" "text.woff2";
  is "application/gzip" "backup.tar.gz"

let test_unknown () =
  let unknown name =
    check string name "application/octet-stream" (type_of name);
    check (option string) name None (Media_type.find Media_type.default name)
  in
  unknown "README";
  unknown "data.xyz";
  unknown ".html";
  unknown "page.html/part"

let test_compresses () =
  let answer expected content_type =
    check bool content_type expected (Media_type.compresses Media_type.default content_type)
  in
  List.iter (answer true)
    [
      "text/html; charset=utf-8"; "Text/CSS"; "text/javascript"; "application/javascript";
      "application/json"; "application/problem+json"; "image/svg+xml"; "application/wasm";
      "font/ttf"; "text/event-stream";
    ];
  List.iter (answer false)
    [ "image/png"; "font/woff2"; "video/mp4"; "application/zip"; "application/octet-stream"; "" ]

let test_add () =
  let table =
    Media_type.(
      default
      |> add ~ext:".gpx" "application/gpx+xml"
      |> add ~ext:".PSD" ~compresses:true "image/vnd.adobe.photoshop; version=1"
      |> add ~ext:".glb" "model/gltf-binary"
      |> add ~ext:".ts" "text/typescript"
      |> add ~ext:".js" "application/javascript")
  in
  check string "a new ending" "application/gpx+xml" (type_of ~table "way.gpx");
  check string "in any case" "image/vnd.adobe.photoshop; version=1" (type_of ~table "a.psd");
  check string "in place of the old type" "application/javascript" (type_of ~table "app.js");
  check string "the default stays" "text/javascript; charset=utf-8" (type_of "app.js");
  let compresses = Media_type.compresses table in
  check bool "a kind of XML" true (compresses "application/gpx+xml");
  check bool "said to compress" true (compresses "image/vnd.adobe.photoshop");
  check bool "not said to compress" false (compresses "model/gltf-binary");
  check bool "text" true (compresses "text/typescript")

let test_add_refuses () =
  let refused what add =
    match add Media_type.default with
    | (_ : Media_type.table) -> failf "%s: accepted" what
    | exception Invalid_argument _ -> ()
  in
  let ending ext = refused ext (Media_type.add ~ext "text/plain") in
  (* No name can have one of these as what [Filename.extension] returns. *)
  List.iter ending [ ""; "."; "css"; ".tar.gz"; "a.css"; ".a/b" ];
  let media_type name = refused name (Media_type.add ~ext:".x" name) in
  List.iter media_type
    [ ""; "text"; "text/"; "/plain"; "text/plain/x"; "te xt/plain"; "text/plain\r\nx: y" ]

(* A client may add parameters, and write the type in any case. *)
let test_is_json () =
  let is expected content_type =
    let headers = [ "Content-Type", content_type ] in
    check bool content_type expected (Kirin.Request.is_json (Kirin.Request.make ~headers `POST "/"))
  in
  List.iter (is true)
    [
      "application/json"; "application/json; charset=utf-8"; "Application/JSON";
      "application/json;charset=utf-8"; "application/merge-patch+json";
    ];
  List.iter (is false)
    [ "application/jsonp"; "application/json-seq"; "text/json"; "application/xml"; "json"; "" ];
  check bool "no type" false (Kirin.Request.is_json (Kirin.Request.make `POST "/"))

let () =
  let case name test = test_case name `Quick test in
  run "Media types"
    [
      ( "table",
        [
          case "the type for a name" test_of_name;
          case "names without a type" test_unknown;
          case "what gzip makes smaller" test_compresses;
          case "add" test_add;
          case "add refuses mistakes" test_add_refuses;
        ] );
      "requests", [ case "is_json" test_is_json ];
    ]
