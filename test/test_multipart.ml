(** Forms with files: RFC 7578, with the delimiters of RFC 2046. *)

open Alcotest
module Body = Kirin_http.Body
module Input = Kirin_http.Input
module Multipart = Kirin.Multipart

(** {1 Requests} *)

module Source = struct
  type t = Cstruct.t -> int

  let read_methods = []
  let single_read read buffer = read buffer
end

let source =
  let handler = Eio.Flow.Pi.source (module Source) in
  fun read -> Eio.Resource.T (read, handler)

(* A source that gives one chunk for each read. *)
let source_of_chunks chunks =
  let left = ref (List.filter (( <> ) "") chunks) in
  source (fun buffer ->
      match !left with
      | [] -> raise End_of_file
      | chunk :: rest ->
        let count = min (String.length chunk) (Cstruct.length buffer) in
        Cstruct.blit_from_string chunk 0 buffer 0 count;
        let after = String.sub chunk count (String.length chunk - count) in
        left := if after = "" then rest else after :: rest;
        count)

let boundary_b = "multipart/form-data; boundary=B"

(* A request that is there as a whole. *)
let whole ?(content_type = Some boundary_b) body =
  let headers = match content_type with Some value -> [ ("Content-Type", value) ] | None -> [] in
  Kirin.Request.make `POST "/upload" ~headers ~body

let max_connection_buffer = 4096

(* A request whose body is still to come from [source]. The buffer of the
   connection starts small, so that it has to grow and to move its bytes. *)
let arriving ?(limit = max_int) framing source =
  let connection = Input.create ~initial_size:8 ~max_size:max_connection_buffer source in
  let body = Body.of_connection connection framing ~ensure:(Input.ensure connection) ~limit in
  let head =
    Printf.sprintf "POST /upload HTTP/1.1\r\nHost: localhost\r\nContent-Type: %s\r\n\r\n" boundary_b
  in
  match Kirin_http.Head.read (Input.create ~max_size:1000 (Eio.Flow.string_source head)) with
  | Ok (_, ({ target = Resource target; _ } as head)) ->
    let peer = `Tcp (Eio.Net.Ipaddr.V4.loopback, 4000) in
    let fork _ = fail "no work goes on here" in
    let time = Kirin_http.Application.no_limit in
    Kirin.Request.of_connection
      { head; target; body; peer; is_secure = false; time; fork; timers = None }
  | Ok (_, { target = Whole_server; _ }) | Error _ -> fail "the head of the request"

(* A request whose body arrives in [chunks]. *)
let request ?limit chunks =
  let length = List.fold_left (fun length chunk -> length + String.length chunk) 0 chunks in
  arriving ?limit (Length length) (source_of_chunks chunks)

(* The same without a Content-Length, each chunk as one of HTTP/1.1. *)
let chunked ?limit chunks =
  let http_chunk chunk = Printf.sprintf "%x\r\n%s\r\n" (String.length chunk) chunk in
  arriving ?limit Chunked (source_of_chunks (List.map http_chunk chunks @ [ http_chunk "" ]))

(** {1 Results} *)

type seen = { name : string; filename : string option; content_type : string option; content : string }

let seen =
  let pp ppf { name; filename; content_type; content } =
    Fmt.pf ppf "{name=%S; filename=%a; content_type=%a; content=%S}" name
      Fmt.(Dump.option (fmt "%S")) filename
      Fmt.(Dump.option (fmt "%S")) content_type
      content
  in
  testable pp ( = )

let error =
  let pp ppf (error : Multipart.error) =
    match error with
    | Field_too_large { name; _ } -> Fmt.pf ppf "%S: %s" name (Multipart.error_message error)
    | Not_multipart | Bad_boundary | Too_many_parts _ | Header_too_large _ | Cut_off | Malformed_part
    | Unreadable _ -> Fmt.string ppf (Multipart.error_message error)
  in
  testable pp ( = )

(* The parts that a function gets to read to their end, and how the form ended. *)
let outcome = pair (list seen) (result unit error)

let read_all ?limits request =
  let parts = ref [] in
  let keep ({ name; filename; content_type; body } : Multipart.part) =
    let content = Eio.Flow.read_all body in
    parts := { name; filename; content_type; content } :: !parts
  in
  let ended = Multipart.iter ?limits request keep in
  (List.rev !parts, ended)

let parse ?limits ?content_type body = read_all ?limits (whole ?content_type body)

(** {1 Bodies} *)

let lines = String.concat "\r\n"

(* A part whose header is [header]; the content is a field unless that says
   otherwise. *)
let part header content = lines [ "--B"; header; ""; content; "" ]
let disposition parameters = "Content-Disposition: form-data; " ^ parameters
let text name content = part (disposition (Printf.sprintf "name=%S" name)) content
let form parts = String.concat "" parts ^ "--B--\r\n"
let field name content = { name; filename = None; content_type = None; content }

let file ?content_type name filename content =
  { name; filename = Some filename; content_type; content }

(** {1 Forms} *)

let test_browser () =
  let boundary = "----WebKitFormBoundary7MA4YWxkTrZu0gW" in
  let body =
    lines
      [ "--" ^ boundary;
        {|Content-Disposition: form-data; name="title"|};
        "";
        "보고서";
        "--" ^ boundary;
        {|Content-Disposition: form-data; name="photo"; filename=""|};
        "Content-Type: application/octet-stream";
        "";
        "";
        "--" ^ boundary;
        {|Content-Disposition: form-data; name="files"; filename="a;b.txt"|};
        "Content-Type: text/plain";
        "";
        "first\r\n";
        "--" ^ boundary;
        {|Content-Disposition: form-data; name="files"; filename="빈 파일.png"|};
        "Content-Type: image/png";
        "";
        "";
        "--" ^ boundary ^ "--";
        "" ]
  in
  let content_type = Some ("multipart/form-data; boundary=" ^ boundary) in
  check outcome "parts"
    ( [ field "title" "보고서";
        file "files" "a;b.txt" ~content_type:"text/plain" "first\r\n";
        file "files" "빈 파일.png" ~content_type:"image/png" "" ],
      Ok () )
    (parse ~content_type body);
  match Multipart.read (whole ~content_type body) with
  | Error e -> failf "read: %a" (pp error) e
  | Ok { fields; files } ->
    check (list (pair string string)) "fields" [ ("title", "보고서") ] fields;
    check (list (pair string string)) "files"
      [ ("files", "a;b.txt"); ("files", "빈 파일.png") ]
      (List.map (fun (name, (file : Multipart.file)) -> (name, file.filename)) files);
    check (option string) "content" (Some "first\r\n")
      (Option.map (fun (file : Multipart.file) -> file.content) (List.assoc_opt "files" files))

let test_text_of_fields () =
  match Multipart.read (whole (form [ text "a" "x\xffy" ])) with
  | Ok { fields; files = [] } -> check (list (pair string string)) "U+FFFD" [ ("a", "x\u{FFFD}y") ] fields
  | Ok _ -> fail "a file"
  | Error e -> failf "%a" (pp error) e

(* What is in a body, and the parts of it. *)
let bodies =
  let one content = (form [ text "a" content ], [ field "a" content ]) in
  let looks_like_a_delimiter =
    [ "see --B here"; "see --B\r\nhere"; "--Bee"; "x\r\n--Bee\r\ny"; "x\r\n--B-\r\ny"; "x\r\n--B--y"; "x\r\n--B\ry";
      "x\r\n--B y\r\n"; "x\r\n--B-- y"; "x\r\n--B--\ry"; "x\r\n--B--\n"; "x\r\n--B \t\ry"; "x\r\n--B- -\r\n";
      "x\n--B\r\ny"; "x\r--B\r\ny"; "x\r\n-B\r\ny"; "x\r\n --B\r\ny"; "x\r\n--b\r\ny" ]
  in
  let after_blanks count = "--B" ^ String.make count ' ' ^ "\r\n" ^ disposition "name=\"b\"" ^ "\r\n\r\n2" in
  let one_with_many_blanks count = "1\r\n" ^ after_blanks count in
  let many_blanks count = form [ text "a" (one_with_many_blanks count) ] in
  let line_breaks = [ ""; "\r"; "\n"; "\r\n"; "\r\n\r\n"; "x\r"; "x\r\n"; "\r\r\n"; "x\r\n-"; "x\r\n--" ] in
  List.map (fun content -> (Printf.sprintf "content %S" content, one content)) (looks_like_a_delimiter @ line_breaks)
  @ [ ("two parts", (form [ text "a" "1"; text "b" "2" ], [ field "a" "1"; field "b" "2" ]));
      ("an empty part before another", (form [ text "a" ""; text "b" "2" ], [ field "a" ""; field "b" "2" ]));
      ("no parts", (form [], []));
      ("no line break at the end", ("--B--", []));
      ("a part without a body", (form [ "--B\r\n" ^ disposition "name=a" ^ "\r\n\r\n" ], [ field "a" "" ]));
      ("blanks after the boundary",
       ( lines [ "--B \t "; disposition "name=a"; ""; "1"; "--B\t"; disposition "name=b"; ""; "2"; "--B-- "; "" ],
         [ field "a" "1"; field "b" "2" ] ));
      ("a delimiter as long as a line of mail", (many_blanks 998, [ field "a" "1"; field "b" "2" ]));
      ("a line that is longer", (many_blanks 999, [ field "a" (one_with_many_blanks 999) ]));
      ("text before the first delimiter",
       ("This is a form.\r\nsee --B\r\n" ^ form [ text "a" "1" ], [ field "a" "1" ]));
      ("a part after the end", (form [ text "a" "1" ] ^ form [ text "admin" "true" ], [ field "a" "1" ])) ]

let test_delimiters () =
  List.iter (fun (what, (body, parts)) -> check outcome what (parts, Ok ()) (parse body)) bodies

(** {1 How the bytes arrive} *)

let broken_bodies =
  [ ("cut off in the content", "--B\r\n" ^ disposition "name=a" ^ "\r\n\r\nabc\r\n--");
    ("a malformed header", form [ text "a" "1"; part (disposition "name") "2" ]);
    ("text after the boundary", form [ text "a" "1" ] |> String.split_on_char 'B' |> String.concat "B x") ]

let rec cut size text =
  if String.length text <= size then [ text ]
  else String.sub text 0 size :: cut size (String.sub text size (String.length text - size))

let test_every_split () =
  let same what body =
    let whole = parse body in
    let arrives how chunks = check outcome (what ^ ", " ^ how) whole (read_all (request chunks)) in
    for i = 0 to String.length body do
      arrives
        (Printf.sprintf "split at %d" i)
        [ String.sub body 0 i; String.sub body i (String.length body - i) ]
    done;
    List.iter (fun size -> arrives (Printf.sprintf "%d bytes at a time" size) (cut size body)) [ 1; 2; 3; 7 ]
  in
  List.iter (fun (what, (body, _)) -> same what body) bodies;
  List.iter (fun (what, body) -> same what body) broken_bodies

(* However much of a form arrives, a part is whole or it is not there. *)
let test_cut_off () =
  let body = form [ text "a" "1\r\n--Bee"; part (disposition {|name="f"; filename="x"|}) "abc"; text "b" "" ] in
  let whole, _ = parse body in
  let end_of_form = String.length body - String.length "\r\n" in
  for length = 0 to end_of_form - 1 do
    let parts, ended = parse (String.sub body 0 length) in
    let what = Printf.sprintf "%d of %d bytes" length (String.length body) in
    check (result unit error) what (Error Multipart.Cut_off) ended;
    check (list seen) what (List.filteri (fun i _ -> i < List.length parts) whole) parts
  done;
  check outcome "all but the last line break" (whole, Ok ()) (parse (String.sub body 0 end_of_form))

(** {1 Headers} *)

let test_content_type () =
  let body = form [ text "a" "1" ] in
  let fine = ([ field "a" "1" ], Ok ()) in
  let refused (error : Multipart.error) = ([], Error error) in
  List.iter
    (fun (content_type, expected) ->
      check outcome (Option.value content_type ~default:"none") expected (parse ~content_type body))
    [ (Some "multipart/form-data; boundary=B", fine);
      (Some "Multipart/Form-Data;Boundary=B", fine);
      (Some {|multipart/form-data; charset=utf-8; boundary="B"; |}, fine);
      (None, refused Not_multipart);
      (Some "", refused Not_multipart);
      (Some "application/x-www-form-urlencoded", refused Not_multipart);
      (Some "multipart/mixed; boundary=B", refused Not_multipart);
      (Some "multipart/form-data-x; boundary=B", refused Not_multipart);
      (Some "multipart/form-data", refused Bad_boundary);
      (Some "multipart/form-data; boundary", refused Bad_boundary);
      (Some "multipart/form-data; boundary=", refused Bad_boundary);
      (Some {|multipart/form-data; boundary=""|}, refused Bad_boundary);
      (Some {|multipart/form-data; boundary="B"C|}, refused Bad_boundary);
      (Some {|multipart/form-data; boundary="B |}, refused Bad_boundary);
      (Some {|multipart/form-data; boundary="B "|}, refused Bad_boundary);
      (Some {|multipart/form-data; boundary="B;"|}, refused Bad_boundary);
      (Some "multipart/form-data; boundary=B; boundary=C", refused Bad_boundary) ];
  let with_boundary boundary =
    let body = lines [ "--" ^ boundary; disposition "name=a"; ""; "1"; "--" ^ boundary ^ "--"; "" ] in
    parse ~content_type:(Some (Printf.sprintf {|multipart/form-data; boundary="%s"|} boundary)) body
  in
  check outcome "every allowed character" fine (with_boundary "azAZ09'()+_,-./:=? x");
  check outcome "70 characters" fine (with_boundary (String.make 70 'b'));
  check outcome "71 characters" (refused Bad_boundary) (with_boundary (String.make 71 'b'))

let test_names () =
  List.iter
    (fun (parameters, name, filename) ->
      check outcome parameters
        ([ { name; filename; content_type = None; content = "1" } ], Ok ())
        (parse (form [ part (disposition parameters) "1" ])))
    [ ({|name="a"|}, "a", None);
      ({|name=""|}, "", None);
      ("name=a;filename=b.txt", "a", Some "b.txt");
      ({|NAME="a" ;	FileName="b.txt" ; ;|}, "a", Some "b.txt");
      ({|name="a; filename=x"; other=1|}, "a; filename=x", None);
      (* Quotation marks and backslashes. *)
      ({|name="a"; filename="a;b.txt"|}, "a", Some "a;b.txt");
      ({|name="say \"a\""; filename="\"b\".txt"|}, {|say "a"|}, Some {|"b".txt|});
      ({|name="a\\b\c"|}, {|a\b\c|}, None);
      ({|name="a"; filename="%22b%22.txt"|}, "a", Some "%22b%22.txt");
      (* Text. *)
      ({|name="파일"; filename="최종 보고서.hwp"|}, "파일", Some "최종 보고서.hwp");
      ("name=\"a\xff\"; filename=\"\xe3\x81.txt\"", "a\u{FFFD}", Some "\u{FFFD}.txt");
      ("name=a; filename*=UTF-8''%EB%B3%B4%EA%B3%A0%EC%84%9C.hwp", "a", Some "보고서.hwp");
      ("name=a; filename*=utf-8'ko'na%c3%afve+plan.txt; filename=plain.txt", "a", Some "naïve+plan.txt");
      (* A path is not a name. *)
      ({|name="a"; filename="../../etc/passwd"|}, "a", Some "passwd");
      ({|name="a"; filename="C:\Users\me\photo.jpg"|}, "a", Some "photo.jpg");
      ({|name="a"; filename="a\b/c"|}, "a", Some "c");
      ({|name="a"; filename="a/b\c"|}, "a", Some "c");
      ({|name="a"; filename="photos/"|}, "a", Some "");
      ({|name="a"; filename=".."|}, "a", Some "");
      ({|name="a"; filename="photos/."|}, "a", Some "");
      ("name=a; filename*=UTF-8''..%2Fsecret", "a", Some "secret");
      ({|name="a"; filename=".hidden"|}, "a", Some ".hidden");
      (* No name for a file that has content. *)
      ({|name="a"; filename=""|}, "a", Some "") ]

let test_file_left_empty () =
  let empty parameters = part (disposition parameters) "" in
  check outcome "nothing chosen" ([ field "a" "" ], Ok ())
    (parse
       (form
          [ empty {|name="photo"; filename=""|};
            empty {|name="a"|};
            empty "name=photo; filename*=UTF-8''" ]));
  check outcome "a file without content" ([ file "photo" "x" "" ], Ok ())
    (parse (form [ empty {|name="photo"; filename="x"|} ]))

let test_other_header_lines () =
  let header = lines [ "content-type:image/\xff; x=\"y\" "; "X-Other: 1"; "CONTENT-DISPOSITION:\tForm-Data; name=a; filename=b" ] in
  check outcome "content type" ([ file "a" "b" ~content_type:"image/\u{FFFD}; x=\"y\"" "1" ], Ok ()) (parse (form [ part header "1" ]))

let test_malformed () =
  let a = disposition "name=a" in
  List.iter
    (fun header ->
      check outcome header ([ field "first" "1" ], Error Malformed_part) (parse (form [ text "first" "1"; part header "2" ])))
    ([ "Content-Type: text/plain";
       "Content-Disposition: attachment; name=a";
       "Content-Disposition: form-data";
       (* Said twice. *)
       lines [ a; a ];
       lines [ "Content-Type: text/plain"; a; "Content-Type: text/html" ];
       (* Not a header line. *)
       lines [ a; "text" ];
       lines [ a; ": 1" ];
       lines [ a; "X : 1" ];
       lines [ a; " folded" ];
       lines [ a; "X: \x00" ];
       lines [ a; "X: \x7f" ];
       a ^ "\nX: 1";
       a ^ "\rX: 1" ]
     @ List.map disposition
         [ {|filename="b"|};
           "name";
           "name=";
           "name =a";
           "name= a";
           "name=a[]";
           {|name="a|};
           {|name="a\"|};
           {|name="a"b|};
           {|name="a" filename="b"|};
           "=a; name=a";
           "name=a; NAME=b";
           "name=a; filename=b; filename=c";
           "name=a; filename*=UTF-8''b; filename*=UTF-8''c";
           "name=a; filename*=b";
           "name=a; filename*=ISO-8859-1''%E9";
           "name=a; filename*=ISO-8859-1''%C3%A9";
           "name=a; filename*=UTF-8''%E9";
           "name=a; filename*=UTF-8''%";
           "name=a; filename*=UTF-8''%4";
           "name=a; filename*=UTF-8''%zz";
           "name=a; filename*=UTF-8''a%00.txt";
           "name=a; filename*=UTF-8''a%0D%0Ab" ])

(* The memory for a parameter must not grow with their number. *)
let test_many_parameters () =
  let cost count =
    let header = disposition ("name=a" ^ String.concat "" (List.init count (fun _ -> {|;x=""|}))) in
    let body = form [ part header "1" ] in
    let before = Gc.allocated_bytes () in
    check outcome "one field" ([ field "a" "1" ], Ok ()) (parse body);
    (Gc.allocated_bytes () -. before) /. float_of_int count
  in
  let few = cost 200 and many = cost 3_000 in
  if many > 2. *. few then failf "%.0f bytes for each of 200 parameters, %.0f for each of 3,000" few many

(** {1 Limits} *)

let test_limits () =
  let generous = Multipart.{ max_parts = max_int; max_header_bytes = max_int; max_field_bytes = max_int } in
  let header = disposition "name=a" in
  let photo = part (disposition "name=f; filename=x") "0123456789" in
  let fields = [ field "a" "123"; field "a" "123" ] in
  let body = form [ part header "123"; part header "123"; photo ] in
  let all_parts = fields @ [ file "f" "x" "0123456789" ] in
  let photo_header = String.length (disposition "name=f; filename=x") + String.length "\r\n\r\n" in
  let limited what ~at ~above limits (parts, (error : Multipart.error)) =
    check outcome (what ^ " at the limit") (all_parts, Ok ()) (parse ~limits:(limits at) body);
    check outcome (what ^ " above the limit") (parts, Error error) (parse ~limits:(limits above) body)
  in
  limited "parts" ~at:3 ~above:2
    (fun max_parts -> { generous with max_parts })
    (fields, Too_many_parts { max_parts = 2 });
  limited "header" ~at:photo_header ~above:(photo_header - 1)
    (fun max_header_bytes -> { generous with max_header_bytes })
    (fields, Header_too_large { max_header_bytes = photo_header - 1 });
  limited "field, not file" ~at:3 ~above:2
    (fun max_field_bytes -> { generous with max_field_bytes })
    ([], Field_too_large { name = "a"; max_field_bytes = 2 });
  let endless text = String.concat "" (List.init 20_000 (fun _ -> text)) in
  let parse body =
    let whole = parse body in
    check outcome "in pieces" whole (read_all (request (cut 1_000 body)));
    whole
  in
  check outcome "a header without an end" ([], Error (Header_too_large { max_header_bytes = 16_384 }))
    (parse ("--B\r\n" ^ endless "X: 1\r\n"));
  check outcome "a header line without an end" ([], Error (Header_too_large { max_header_bytes = 16_384 }))
    (parse ("--B\r\nX: " ^ endless "1234"));
  check outcome "default number of parts" ([], Ok ())
    (parse (form (List.init 1_000 (fun _ -> part (disposition "name=a; filename=\"\"") ""))));
  check outcome "more than the default number of parts" ([], Error (Too_many_parts { max_parts = 1_000 }))
    (parse (form (List.init 1_001 (fun _ -> part (disposition "name=a; filename=\"\"") ""))));
  let mib = 1024 * 1024 in
  let field_of length = form [ text "a" (String.make length 'x') ] in
  check (result unit error) "default size of a field" (Ok ()) (snd (parse (field_of mib)));
  check outcome "more than the default size of a field"
    ([], Error (Field_too_large { name = "a"; max_field_bytes = mib }))
    (parse (field_of (mib + 1)))

(* Each limit gives the same result however the form arrives. *)
let test_limits_and_arrival () =
  let header = disposition "name=a" in
  let body = form [ part header "12345"; part (disposition "name=f; filename=x") "\r\n--Bee" ] in
  let whole_header = String.length header + String.length "\r\n\r\n" in
  List.iter
    (fun (max_parts, max_header_bytes, max_field_bytes) ->
      let limits = Multipart.{ max_parts; max_header_bytes; max_field_bytes } in
      check outcome
        (Printf.sprintf "%d parts, %d for a header, %d for a field" max_parts max_header_bytes max_field_bytes)
        (parse ~limits body)
        (read_all ~limits (request (cut 1 body))))
    [ (0, 1_000, 1_000); (1, 1_000, 1_000); (2, 1_000, 1_000);
      (2, 0, 1_000); (2, whole_header - 1, 1_000); (2, whole_header, 1_000);
      (2, 1_000, 0); (2, 1_000, 1); (2, 1_000, 4); (2, 1_000, 5) ]

(* A body that is too long, or does not arrive, is an error like the others. *)
let test_unreadable_body () =
  let body = form [ text "a" "1"; text "b" "2" ] in
  let limit = String.length body - 1 in
  let ends what request parts expected =
    check outcome (what ^ ", part by part") (parts, Error expected) (read_all (request ()));
    check (result unit error) (what ^ ", in memory") (Error expected)
      (Result.map (fun (_ : Multipart.t) -> ()) (Multipart.read (request ())))
  in
  ends "announced as too long" (fun () -> request ~limit [ body ]) [] (Unreadable (Too_large { limit }));
  ends "too long in the end" (fun () -> chunked ~limit (cut 1 body)) [ field "a" "1" ]
    (Unreadable (Too_large { limit }));
  ends "the connection ended"
    (fun () -> arriving (Length (String.length body)) (source_of_chunks [ String.sub body 0 limit ]))
    [ field "a" "1" ] (Unreadable Cut_short);
  let longer_allowed = request ~limit [ body ] in
  Kirin.Request.set_body_limit (limit + 1) longer_allowed;
  check outcome "allowed for this request" ([ field "a" "1"; field "b" "2" ], Ok ()) (read_all longer_allowed)

let test_statuses () =
  let status = testable (Fmt.using Http.Status.to_int Fmt.int) ( = ) in
  List.iter
    (fun (error, expected) ->
      check status (Multipart.error_message error) expected (Multipart.status error))
    [ (Multipart.Not_multipart, `Unsupported_media_type);
      (Bad_boundary, `Bad_request);
      (Cut_off, `Bad_request);
      (Malformed_part, `Bad_request);
      (Too_many_parts { max_parts = 1 }, `Request_entity_too_large);
      (Header_too_large { max_header_bytes = 1 }, `Request_entity_too_large);
      (Field_too_large { name = "a"; max_field_bytes = 1 }, `Request_entity_too_large);
      (Unreadable (Too_large { limit = 1 }), `Request_entity_too_large);
      (Unreadable Timed_out, `Request_timeout);
      (Unreadable Cut_short, `Bad_request);
      (Unreadable Bad_chunk, `Bad_request) ]

(** {1 Part by part} *)

let head_of_file = "--B\r\n" ^ disposition "name=f; filename=x" ^ "\r\n\r\n"
let end_of_form = "\r\n--B--\r\n"

let test_files_are_not_kept () =
  let size = 3_000_000 in
  let total = String.length head_of_file + size + String.length end_of_form in
  let byte i =
    let i_of_end = i - String.length head_of_file - size in
    if i < String.length head_of_file then head_of_file.[i]
    else if i_of_end >= 0 then end_of_form.[i_of_end]
    else 'x'
  in
  let arrived = ref 0 in
  let upload =
    source (fun buffer ->
        if !arrived = total then raise End_of_file;
        let count = min (Cstruct.length buffer) (total - !arrived) in
        for i = 0 to count - 1 do
          Cstruct.set_char buffer i (byte (!arrived + i))
        done;
        arrived := !arrived + count;
        count)
  in
  (* One of the connection, and the one that looks for delimiters. *)
  let buffers = max_connection_buffer + (64 * 1024) in
  let handed_over = ref (String.length head_of_file) in
  let buffer = Cstruct.create 1000 in
  let rec save (part : Multipart.part) =
    match Eio.Flow.single_read part.body buffer with
    | exception End_of_file -> ()
    | count ->
      handed_over := !handed_over + count;
      if !arrived - !handed_over > buffers then
        failf "%d bytes wait although the function reads" (!arrived - !handed_over);
      save part
  in
  check (result unit error) "ended" (Ok ()) (Multipart.iter (arriving (Length total) upload) save);
  check int "every byte of the file" (total - String.length end_of_form) !handed_over

let test_unread_content () =
  let body =
    form [ part (disposition "name=f; filename=x") "0123456789\r\n--Bee"; text "a" "1"; part (disposition "name=g; filename=y") "abc" ]
  in
  let names = ref [] in
  let first_byte = Cstruct.create 1 in
  let look (part : Multipart.part) =
    names := part.name :: !names;
    if part.name = "g" then begin
      check int "one byte" 1 (Eio.Flow.single_read part.body first_byte);
      check char "the first" 'a' (Cstruct.get_char first_byte 0)
    end
  in
  check (result unit error) "ended" (Ok ()) (Multipart.iter (request (cut 5 body)) look);
  check (list string) "every part" [ "f"; "a"; "g" ] (List.rev !names)

let test_end_of_content () =
  let look (part : Multipart.part) =
    check string "content" "abc" (Eio.Flow.read_all part.body);
    check string "nothing more" "" (Eio.Flow.read_all part.body)
  in
  check (result unit error) "ended" (Ok ())
    (Multipart.iter (request [ head_of_file; "abc"; end_of_form ]) look)

let test_broken_upload () =
  let cleaned_up = ref false in
  let save (part : Multipart.part) =
    Fun.protect ~finally:(fun () -> cleaned_up := true) (fun () -> ignore (Eio.Flow.read_all part.body))
  in
  check (result unit error) "reading raises" (Error Multipart.Cut_off)
    (Multipart.iter (request [ head_of_file; "abc" ]) save);
  check bool "the function can clean up" true !cleaned_up;
  let swallow what ?limits request (expected : Multipart.error) =
    let again = ref None in
    let read_twice (part : Multipart.part) =
      let read () = try Ok (Eio.Flow.read_all part.body) with Multipart.Failed e -> Error e in
      let first = read () in
      again := Some (first, read ())
    in
    check (result unit error) (what ^ ", caught") (Error expected)
      (Multipart.iter ?limits request read_twice);
    check (option (pair (result string error) (result string error))) (what ^ ", read again")
      (Some (Error expected, Error expected))
      !again
  in
  let whole_file = head_of_file ^ "abc" ^ end_of_form in
  swallow "cut off" (request [ head_of_file; "abc" ]) Cut_off;
  swallow "the connection ended"
    (arriving (Length (String.length whole_file)) (source_of_chunks [ head_of_file; "abc" ]))
    (Unreadable Cut_short);
  let too_large what limit =
    swallow ("too large in " ^ what) (chunked ~limit (cut 1 whole_file)) (Unreadable (Too_large { limit }))
  in
  too_large "the content" (String.length head_of_file + 2);
  too_large "the last delimiter" (String.length whole_file - 1);
  swallow "a field too large"
    ~limits:{ Multipart.default_limits with max_field_bytes = 2 }
    (request [ form [ text "a" "123" ] ])
    (Field_too_large { name = "a"; max_field_bytes = 2 })

exception Disk_full

let test_other_exceptions () =
  let body = form [ text "a" "1" ] in
  check_raises "of the function" Disk_full (fun () ->
      ignore (Multipart.iter (request [ body ]) (fun _ -> raise Disk_full)));
  check (result unit error) "to refuse the form" (Error Multipart.Malformed_part)
    (Multipart.iter (request [ body ]) (fun _ -> raise (Multipart.Failed Malformed_part)))

let test_after_the_function () =
  let kept = ref None in
  let keep (part : Multipart.part) = kept := Some part.body in
  let body = form [ text "a" "1"; text "b" "2" ] in
  let too_late what =
    match Option.map Eio.Flow.read_all !kept with
    | exception Invalid_argument _ -> ()
    | Some _ | None -> failf "a part can be read after its function has %s" what
  in
  check (result unit error) "ended" (Ok ()) (Multipart.iter (request [ body ]) keep);
  too_late "returned";
  let keep_and_raise part = keep part; raise Disk_full in
  check_raises "raised" Disk_full (fun () -> ignore (Multipart.iter (request [ body ]) keep_and_raise));
  too_late "raised"

let test_body_that_was_read () =
  let body = form [ text "a" "1" ] in
  let expected = ([ field "a" "1" ], Ok ()) in
  let request = request [ body ] in
  check string "read by a middleware" body (Kirin.Request.body request);
  check outcome "still there" expected (read_all request);
  check outcome "and again" expected (read_all request)

(* As with the other forms: a middleware may read one, and the handler again. *)
let test_read_again () =
  let body = form [ text "_csrf" "token"; text "a" "1" ] in
  let request = request [ body ] in
  let fields () = Result.map (fun (form : Multipart.t) -> form.fields) (Multipart.read request) in
  let expected = Ok [ ("_csrf", "token"); ("a", "1") ] in
  let fields_or_error = result (list (pair string string)) error in
  check fields_or_error "by a middleware" expected (fields ());
  check fields_or_error "by the handler" expected (fields ());
  check outcome "part by part" ([ field "_csrf" "token"; field "a" "1" ], Ok ()) (read_all request);
  check string "as it is" body (Kirin.Request.body request)

let test_read_once () =
  let request = request [ form [ text "a" "1" ] ] in
  let raises what read =
    match read () with
    | exception Invalid_argument _ -> ()
    | () -> failf "%s after the parts are gone" what
  in
  check (result unit error) "ended" (Ok ()) (Multipart.iter request ignore);
  raises "the body" (fun () -> ignore (Kirin.Request.body request));
  raises "the parts" (fun () -> ignore (Multipart.iter request ignore))

let () =
  run "Multipart"
    [ ( "forms",
        [ test_case "as a browser sends them" `Quick test_browser;
          test_case "text of fields" `Quick test_text_of_fields;
          test_case "delimiters" `Quick test_delimiters;
          test_case "a file input left empty" `Quick test_file_left_empty ] );
      ( "arrival",
        [ test_case "in two pieces, split anywhere" `Quick test_every_split;
          test_case "cut off anywhere" `Quick test_cut_off ] );
      ( "headers",
        [ test_case "Content-Type of the request" `Quick test_content_type;
          test_case "names" `Quick test_names;
          test_case "other lines" `Quick test_other_header_lines;
          test_case "malformed" `Quick test_malformed;
          test_case "many parameters" `Quick test_many_parameters ] );
      ( "limits",
        [ test_case "each has its error" `Quick test_limits;
          test_case "in one piece and byte by byte" `Quick test_limits_and_arrival;
          test_case "a body that cannot be read" `Quick test_unreadable_body;
          test_case "statuses" `Quick test_statuses ] );
      ( "parts",
        [ test_case "files are not kept" `Quick test_files_are_not_kept;
          test_case "content that is not read" `Quick test_unread_content;
          test_case "end of the content" `Quick test_end_of_content;
          test_case "an upload that breaks off" `Quick test_broken_upload;
          test_case "other exceptions" `Quick test_other_exceptions;
          test_case "read too late" `Quick test_after_the_function;
          test_case "a body that was read before" `Quick test_body_that_was_read;
          test_case "only once" `Quick test_read_once ] );
      ( "in memory",
        [ test_case "read again" `Quick test_read_again ] ) ]
