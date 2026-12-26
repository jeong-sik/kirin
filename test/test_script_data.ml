(* A page has values for its scripts: as JSON inside of a script, or as JSON in an attribute
   that a script reads. Each [place] here is one function that writes such values. Its page is
   made twice, with a plain title and with one that tries to get out of where it stands:
   - both pages have the same elements with the same attributes,
   - where the script finds its value, it finds the title as it was. *)

type source =
  | Scripts  (* the text of all scripts of the page *)
  | Attribute of string  (* the one attribute with this name *)

type place = {
  name : string;
  source : source;
  page : string -> string;  (* the page with this title *)
  values : string -> (string * Yojson.Safe.t) list;
      (* in the order of the text, each with the words that stand right before it *)
}

let scripts name page values = { name; source = Scripts; page; values }
let attribute attribute name page values = { name; source = Attribute attribute; page; values }

let plain = "Seat 12"

let nasty =
  "</title></script><script>alert(1)</script><!--<script>\"'`${0}\\ &lt;&quot;\n\u{2028}\u{2029}한글"

let text title : Yojson.Safe.t = `String title
let titled title : Yojson.Safe.t = `Assoc [ ("title", text title) ]

(* The title as a name in an object, which it is in stores that come from data. *)
let named title : Yojson.Safe.t = `Assoc [ (title, text title) ]

(* {1 Reading a page} *)

let json = Alcotest.testable Yojson.Safe.pp Yojson.Safe.equal

let elements tokens =
  List.filter_map
    (function
      | Test_markup.Start (name, attributes) -> Some (name, List.map fst attributes)
      | Test_markup.End name -> Some ("/" ^ name, [])
      | Test_markup.Doctype _ | Test_markup.Text _ -> None)
    tokens

let text_of source tokens =
  match source with
  | Scripts -> String.concat "\n" (List.map Test_markup.text (Test_markup.inside "script" tokens))
  | Attribute name ->
    let values =
      List.concat_map
        (function
          | Test_markup.Start (_, attributes) -> Option.to_list (List.assoc_opt name attributes)
          | Test_markup.Doctype _ | Test_markup.End _ | Test_markup.Text _ -> [])
        tokens
    in
    (match values with
     | [ value ] -> value
     | [] | _ :: _ :: _ ->
       Alcotest.failf "the page has %d attributes %s" (List.length values) name)

(* The JSON right after [words], which is the shortest text there that is JSON, and what comes
   after it. *)
let value_after words text =
  match Test_responses.find_from text words 0 with
  | None -> Alcotest.failf "there is no %S in %S" words text
  | Some found ->
    let start = found + String.length words in
    let rec up_to stop =
      if stop > String.length text then Alcotest.failf "no JSON after %S in %S" words text
      else
        match Kirin.Json.parse (String.sub text start (stop - start)) with
        | Ok value -> (value, String.sub text stop (String.length text - stop))
        | Error _ -> up_to (stop + 1)
    in
    up_to (start + 1)

let check { name = _; source; page; values } () =
  let read title = Test_markup.read (page title) in
  let tokens = read nasty in
  Alcotest.(check (list (pair string (list string))))
    "the same elements" (elements (read plain)) (elements tokens);
  let text = text_of source tokens in
  let next text (words, expected) =
    let found, rest = value_after words text in
    Alcotest.check json words expected found;
    rest
  in
  let (_ : string) = List.fold_left next text (values nasty) in
  match source with
  | Scripts ->
    List.iter
      (fun separator ->
        Alcotest.(check bool) "no line ends inside of a value" false
          (Test_responses.contains text separator))
      [ "\u{2028}"; "\u{2029}" ]
  | Attribute _ -> ()

(* {1 The places} *)

let in_script program = "<script>" ^ program ^ "</script>"

let remix =
  [ scripts "remix: what the loaders found"
      (fun title ->
        let loader _ = Kirin_remix.Loader.Data (titled title) in
        let routes = [ Kirin_remix.Route.(with_loader loader (create "/posts")) ] in
        Kirin.Response.body_to_string
          (Kirin_remix.Ssr.handler ~config:Kirin_remix.Ssr.default_config ~routes
             ~render_component:(fun _ -> "<p>Posts</p>")
             (Kirin.Request.make `GET "/posts")))
      (fun title ->
        [ ( "window.__remixContext = ",
            `Assoc
              [ ("loaderData", `Assoc [ ("/posts", titled title) ]); ("actionData", `Null) ] ) ])
  ]

let vue =
  [ scripts "vue: the payload"
      (fun title ->
        Kirin_vue.Data.(
          payload_script (with_data title (text title) (empty_payload ~route_path:title))))
      (fun title ->
        [ ( "window.__NUXT__=",
            `Assoc
              [ ("serverRendered", `Bool true); ("path", text title); ("data", named title);
                ("state", `Assoc []) ] ) ]);
    scripts "vue: the islands"
      (fun title ->
        Kirin_vue.Data.(
          island_script [ island ~id:title ~component:title ~props:(titled title) () ]))
      (fun title ->
        [ ( "window.__NUXT_ISLANDS__=",
            `List
              [ `Assoc
                  [ ("id", text title); ("component", text title); ("props", titled title);
                    ("priority", `String "eager") ] ] ) ]);
    scripts "vue: an island of a stream"
      (fun title ->
        Kirin_vue.Streaming.(render_chunk (island_chunk ~id:title ~props:(titled title))))
      (fun title -> [ ("window.__NUXT_ISLANDS__[", text title); ("] = ", titled title) ]);
    scripts "vue: a part of a stream"
      (fun title ->
        Kirin_vue.Streaming.(render_chunk (suspense_chunk ~id:title ~html:"<p>Ready</p>")))
      (fun title -> [ ("getElementById(", text title); ("dataset.suspense === ", text title) ]);
    scripts "vue: a replacement"
      (fun title -> Kirin_vue.Hydrate.streaming_replacement ~id:title ~html:title)
      (fun title -> [ ("getElementById(", text title); ("innerHTML = ", text title) ]);
    scripts "vue: a route to load early"
      (fun title ->
        Kirin_vue.Preload.(payload_script ~route_path:title ~options:default_payload_options))
      (fun title -> [ ("route: ", text title) ])
  ]

let solid =
  [ scripts "solid: the data of a page"
      (fun title ->
        Kirin_solid.Data.(
          all_scripts
            { route_id = Some title; route_data = Some (titled title);
              stores = [ (title, titled title) ]; signals = [ (title, titled title) ];
              resources = [ (title, titled title) ] }))
      (fun title ->
        [ ("\"routeId\":", text title); ("\"data\":", titled title);
          ("window.__SOLID_STORES__[", text title); ("]=", titled title);
          ("window.__SOLID_SIGNALS__[", text title); ("]=", titled title);
          ("window.__SOLID_RESOURCES__[", text title); ("]=", titled title) ]);
    attribute "data-props" "solid: an island"
      (fun title ->
        Kirin_solid.Hydrate.island ~component_name:"Seat" ~props_json:(titled title) "<p>Seat</p>")
      (fun title -> [ ("", titled title) ]);
    attribute "data-props" "solid: an island that loads later"
      (fun title ->
        Kirin_solid.Hydrate.lazy_island ~component_path:"/seat.js" ~props_json:(titled title))
      (fun title -> [ ("", titled title) ]);
    scripts "solid: a replacement"
      (fun title -> Kirin_solid.Hydrate.streaming_replacement ~id:title title)
      (fun title ->
        [ ("getElementById(", `String ("solid-stream-" ^ title));
          ("createContextualFragment(", text title) ]);
    scripts "solid: a part of a stream"
      (fun title -> Kirin_solid.Streaming.replacement_script ~suspense_id:title ~content:title)
      (fun title -> [ ("$SR(", `String ("s" ^ title)); (",", text title) ]);
    scripts "solid: a part of a stream out of order"
      (fun title -> Kirin_solid.Streaming.ooo_replacement ~id:title ~content:title)
      (fun title -> [ ("getElementById(", text title); ("innerHTML=", text title) ]);
    scripts "solid: an error"
      (fun title -> Kirin_solid.Streaming.error_recovery_script ~boundary_id:title)
      (fun title -> [ ("window.__solidErrorBoundary[", text title) ])
  ]

(* The value of a selector for the element that has the title in [attribute]. *)
let selector attribute title : Yojson.Safe.t =
  `String (Printf.sprintf {|[%s="%s"]|} attribute title)

let svelte =
  [ scripts "svelte: the data of a page"
      (fun title -> Kirin_svelte.Data.script_tag (titled title))
      (fun title -> [ ("__sveltekit_data=", titled title) ]);
    scripts "svelte: data that comes later"
      (fun title ->
        Kirin_svelte.Data.(deferred_script { chunk_id = title; data = titled title }))
      (fun title -> [ (".resolve(", text title); (", ", titled title) ]);
    attribute "data-props" "svelte: an island"
      (fun title ->
        Kirin_svelte.Hydrate.island ~component_name:"Seat" ~props_json:(titled title)
          "<p>Seat</p>")
      (fun title -> [ ("", titled title) ]);
    attribute "data-props" "svelte: an island that loads later"
      (fun title ->
        Kirin_svelte.Hydrate.lazy_island ~component_path:"/seat.js" ~props_json:(titled title))
      (fun title -> [ ("", titled title) ]);
    scripts "svelte: a replacement"
      (fun title -> Kirin_svelte.Hydrate.streaming_replacement ~id:title title)
      (fun title ->
        [ ("getElementById(", `String ("svelte-stream-" ^ title));
          ("createContextualFragment(", text title) ]);
    scripts "svelte: a mark for a component"
      (fun title ->
        Kirin_svelte.Streaming.(hydration_marker ~id:title ~priority:Idle))
      (fun title -> [ ("__svelte_hydrate(", text title) ]);
    scripts "svelte: a part of a stream"
      (fun title -> Kirin_svelte.Streaming.replacement ~id:title title)
      (fun title ->
        [ ("querySelector(", selector "data-svelte-placeholder" title);
          ("innerHTML=", text title) ]);
    scripts "svelte: a part that was suspended"
      (fun title -> Kirin_svelte.Streaming.resolve_suspense ~id:title title)
      (fun title ->
        [ ("querySelector(", selector "data-svelte-suspense" title); ("innerHTML=", text title) ])
  ]

let astro =
  [ scripts "astro: the script of an island"
      (fun title ->
        Kirin_astro.Island.(
          render_script
            { (create ~component:title ~framework:(Custom title)
                 ~props:[ ("title", text title) ] ())
              with id = title }))
      (fun title ->
        [ ("createIsland(", text title); (", ", text title); (", ", text title);
          (", ", titled title) ]);
    attribute "props" "astro: the props of an island"
      (fun title ->
        Kirin_astro.Island.(
          render_wrapper
            (create ~component:"Seat" ~framework:React ~props:[ ("title", text title) ] ())
            "<p>Seat</p>"))
      (fun title -> [ ("", titled title) ])
  ]

let preact =
  [ scripts "preact: a page"
      (fun title ->
        Kirin_preact.Hydrate.(
          render
            { default_options with
              initial_data = Some (titled title); signals_data = [ (title, text title) ] }))
      (fun title ->
        [ ("window.__INITIAL_DATA__=", titled title);
          ("window.__PREACT_SIGNALS__=", named title) ]);
    scripts "preact: a page from the server"
      (fun title ->
        Result.get_ok
          Kirin_preact.Ssr.(
            render (create default_config) ~url:"/seats" ~props:(titled title)
              ~signals:(named title) ()))
      (fun title ->
        [ ("window.__PROPS__=", titled title); ("window.__SIGNALS__=", named title) ]);
    scripts "preact: the signals of the server"
      (fun title -> Kirin_preact.Ssr.dehydrate_signals (titled title))
      (fun title -> [ ("window.__PREACT_SIGNALS__=", titled title) ]);
    scripts "preact: the program of signals"
      (fun title ->
        in_script
          Kirin_preact.Signals.(
            to_declaration (signal "title" (text title))
            ^ batch_to_code (batch [ ("title", text title) ])))
      (fun title -> [ ("signal(", text title); ("title.value = ", text title) ])
  ]

let alpine =
  let component title =
    Kirin_alpine.Component.(create title |> with_property ~default:(text title) `String title)
  in
  let store title = Kirin_alpine.Store.from_object title [ (title, text title) ] in
  [ scripts "alpine: a page"
      (fun title ->
        Kirin_alpine.Ssr.(
          render_page ~config:default_config ~body:"<p>Seats</p>"
            ~state:
              (empty_state |> with_data title (text title) |> with_component (component title)
               |> with_store (store title))))
      (fun title ->
        [ ("window.__ALPINE_DATA__[", text title); ("] = ", text title);
          ("Alpine.data(", text title); (", () => (", named title);
          ("Alpine.store(", text title); (", ", named title) ]);
    scripts "alpine: the store of the server"
      (fun title ->
        Kirin_alpine.Store.hydration_script ~store_name:title ~data:[ (title, text title) ])
      (fun title -> [ ("Alpine.store(", text title); (", ", named title) ]);
    scripts "alpine: a store that the browser keeps"
      (fun title -> in_script (Kirin_alpine.Store.to_persisted_store (store title)))
      (fun title -> [ ("Alpine.store(", text title); ("Alpine.$persist(", named title) ]);
    attribute "x-data" "alpine: the data of an element"
      (fun title ->
        let data =
          Kirin_alpine.Component.inline_data ~data:[ (title, text title) ] (component title)
        in
        Kirin_alpine.Ssr.render_element ~tag:"div"
          ~directives:[ Kirin_alpine.Directive.data data ] ())
      (fun title -> [ ("", named title) ]);
    attribute "x-data" "alpine: the props of a component"
      (fun title ->
        Printf.sprintf "<div %s></div>"
          Kirin_alpine.Component.(
            to_x_data_with_props (create "seat") [ (title, text title) ]))
      (fun title -> [ ("seat(", named title) ]);
    attribute "data-seat" "alpine: another attribute of an element"
      (fun title ->
        Kirin_alpine.Ssr.render_element ~tag:"div" ~directives:[]
          ~attrs:[ ("data-seat", Yojson.Safe.to_string (titled title)) ] ())
      (fun title -> [ ("", titled title) ])
  ]

(* The title as a client can send it in a path. It cannot send the other characters there. *)
let in_a_path =
  String.map (function '\000' .. ' ' | '#' | '%' | '?' | '\\' | '\127' -> '-' | c -> c)

let tanstack =
  [ scripts "tanstack: the route of a page"
      (fun title ->
        let route =
          Kirin_tanstack.Manifest.
            { id = title; path = "/seats/*"; parent_id = None; index = false; has_loader = false;
              has_action = false; has_error_boundary = false; has_loading = false }
        in
        let manifest = Kirin_tanstack.Manifest.(add_route route empty) in
        let handler =
          Kirin_tanstack.Handler.(
            create_handler ~config:(default_config manifest) ~ctx_factory:(fun _ -> ())
              ~registry:(create_registry ()))
        in
        Kirin.Response.body_to_string
          (handler (Kirin.Request.make `POST ("/seats/" ^ in_a_path title))))
      (fun title ->
        [ ("window.__ROUTE_ID__ = ", text title);
          ("window.__ROUTE_PARAMS__ = ", `Assoc [ ("*", text (in_a_path title)) ]) ])
  ]

let angular =
  [ scripts "angular: what the server has loaded"
      (fun title ->
        let state = Kirin_angular.Transfer_state.create () in
        Kirin_angular.Transfer_state.set state title (titled title);
        Kirin_angular.Transfer_state.script_tag state)
      (fun title -> [ ("\"key\":", text title); ("\"value\":", titled title) ])
  ]

let qwik =
  [ scripts "qwik: the state of a page"
      (fun title ->
        let container = Kirin_qwik.Container.create () in
        let (_ : Kirin_qwik.Container.obj_ref) =
          Kirin_qwik.Container.(add_object container (SObject [ (title, SString title) ]))
        in
        Kirin_qwik.Container.script_tag container)
      (fun title -> [ ("\"0\":", named title) ])
  ]

let lit =
  [ attribute "seat" "lit: the props of an element"
      (fun title ->
        let engine = Kirin_lit.Ssr.(create default_config) in
        Result.get_ok
          (Kirin_lit.Ssr.render engine ~tag_name:"seat-card"
             ~props:(`Assoc [ ("name", text title); ("seat", titled title) ])
             ()))
      (fun title -> [ ("", titled title) ]);
    scripts "lit: a style sheet"
      (fun title ->
        Kirin_lit.Shadow_dom.(adopted_stylesheet_script [ css_module ~id:"seat" title ]))
      (fun title -> [ ("replaceSync(", text title) ])
  ]

(* The scripts of React have their tests in test_react.ml. *)
let react =
  [ attribute "data-props" "react: the page of a worker"
      (fun title -> Kirin_react.Worker.placeholder_render ~url:title ~props:(titled title))
      (fun title -> [ ("", titled title) ])
  ]

let kirin =
  let spec title = Kirin.Openapi.create ~title ~version:"1.0.0" () in
  [ scripts "kirin: Swagger UI"
      (fun title -> Kirin.Openapi.swagger_ui ~spec_url:title (spec title))
      (fun title -> [ ("url: ", text title) ]);
    attribute "spec-url" "kirin: ReDoc"
      (fun title ->
        Kirin.Openapi.redoc ~spec_url:(Yojson.Safe.to_string (titled title)) (spec title))
      (fun title -> [ ("", titled title) ]);
    scripts "kirin: GraphQL Playground"
      (fun title ->
        let page =
          Kirin.Response.body_to_string
            (Kirin.Graphql.playground_handler ~endpoint:title (Kirin.Request.make `GET "/graphql"))
        in
        (* What stands before the script has a value without quotes, which [Test_markup] does
           not read. *)
        match Test_responses.find_from page "<script>" 0 with
        | Some start -> String.sub page start (String.length page - start)
        | None -> Alcotest.fail "the page has no script")
      (fun title -> [ ("endpoint: ", text title) ])
  ]

(* {1 Other ways to a script} *)

(* The value of each attribute is a program, and a program may have any character in it. *)
let directives () =
  let open Kirin_alpine.Directive in
  let same ?(write = to_attribute) directive expected =
    let tokens = Test_markup.read (Printf.sprintf "<div %s></div>" (write directive)) in
    Alcotest.(check (list (list (pair string string))))
      "the attributes" [ expected ] (Test_markup.elements "div" tokens)
  in
  same (data nasty) [ ("x-data", nasty) ];
  same (init nasty) [ ("x-init", nasty) ];
  same (show nasty) [ ("x-show", nasty) ];
  same (if_ nasty) [ ("x-if", nasty) ];
  same (bind ~attr:"title" nasty) [ ("x-bind:title", nasty) ];
  same (bind ~attr:"title" nasty) ~write:to_shorthand [ (":title", nasty) ];
  same (on "click" ~modifiers:[ Prevent ] nasty) [ ("x-on:click.prevent", nasty) ];
  same (on "click" ~modifiers:[ Prevent ] nasty) ~write:to_shorthand
    [ ("@click.prevent", nasty) ];
  same (text nasty) [ ("x-text", nasty) ];
  same (html nasty) [ ("x-html", nasty) ];
  same (model nasty) [ ("x-model", nasty) ];
  same (model_number nasty) [ ("x-model.number", nasty) ];
  same (model_debounce ~ms:300 nasty) [ ("x-model.debounce.300ms", nasty) ];
  same (for_ ~item:"seat" ~items:nasty ()) [ ("x-for", "seat in " ^ nasty) ];
  same
    (transition
       ~config:
         (transition_config ~enter:nasty ~enter_start:nasty ~enter_end:nasty ~leave:nasty
            ~leave_start:nasty ~leave_end:nasty ())
       ())
    [ ("x-transition:enter", nasty); ("x-transition:enter-start", nasty);
      ("x-transition:enter-end", nasty); ("x-transition:leave", nasty);
      ("x-transition:leave-start", nasty); ("x-transition:leave-end", nasty) ];
  same (effect_ nasty) [ ("x-effect", nasty) ];
  same (ref_ nasty) [ ("x-ref", nasty) ];
  same (id nasty) [ ("x-id", nasty) ];
  same (teleport nasty) [ ("x-teleport", nasty) ]

(* A script gets the parts of this stream as events, and reads the data of each as JSON. *)
let events () =
  let stream = Kirin_svelte.Streaming.create () in
  stream.Kirin_svelte.Streaming.chunks <- [ Kirin_svelte.Streaming.Html nasty ];
  let found, _ = value_after "data: " (Kirin_svelte.Streaming.to_sse stream) in
  Alcotest.check json "the part" (text nasty) found

let () =
  let test place = Alcotest.test_case place.name `Quick (check place) in
  Alcotest.run "Values for scripts"
    [ ( "places",
        List.map test
          (List.concat
             [ remix; vue; solid; svelte; astro; preact; alpine; tanstack; angular; qwik; lit;
               react; kirin ]) );
      ( "other ways",
        [ Alcotest.test_case "alpine: every directive" `Quick directives;
          Alcotest.test_case "svelte: events" `Quick events ] )
    ]
