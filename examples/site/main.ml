(** A small site: a style sheet that browsers keep until it changes, pages that a
    CDN may keep, and a list that is made once for everybody who needs it.

    Run it at the root of this repository: dune exec examples/site/main.exe

    {v
curl -i localhost:8000/               the page names /assets/app.<hash>.css
curl -i localhost:8000/posts/unicorn  with ETag, Cache-Control and Vary
curl -i localhost:8000/posts/unicorn -H 'If-None-Match: <the ETag of before>'
                                      304, and the page is not made
    v} *)

open Kirin

(* -- What the site shows. A real one has this in a database ------------------- *)

type post = { slug : string; revision : int; title : string; text : string }

let posts =
  [
    { slug = "unicorn"; revision = 3; title = "Unicorns"; text = "They have one horn." };
    { slug = "giraffe"; revision = 1; title = "Giraffes"; text = "They have two horns." };
  ]

let find slug = List.find_opt (fun post -> String.equal post.slug slug) posts

(* -- Pages ------------------------------------------------------------------- *)

(* With [Static.live] in place of [Static.load_exn], a change of the style sheet
   shows as soon as the page is loaded again. *)
let assets = Static.load_exn ~at:"/assets" "examples/site/public"

(* The layout is in the program, and the name of the style sheet is in each page. So a
   page changes with a new release, also when nobody has edited its text. *)
let release = Digest.to_hex (Digest.file Sys.executable_name) ^ Static.version assets

let layout =
  template_parse_exn
    {|<!doctype html>
<html lang="en">
  <head>
    <meta charset="utf-8">
    <title>{{title}}</title>
    <link rel="stylesheet" href="{{style}}">
  </head>
  <body>
    <h1>{{title}}</h1>
    <p>{{text}}</p>
    {{#each links}}<p><a href="/posts/{{slug}}">{{title}}</a></p>{{/each}}
  </body>
</html>
|}

let page ~title ~text links =
  let link post = `Assoc [ "slug", `String post.slug; "title", `String post.title ] in
  template_html
    (template_context_of
       [
         "title", `String title;
         "text", `String text;
         "links", `List (List.map link links);
         "style", `String (Static.url assets "app.css");
       ])
    layout

(* One request makes the list. The others that need it at that moment wait for it,
   and for a minute it is the same for everybody. *)
let front_page = Cache.create ~default_ttl:60. ()

let home _req =
  page ~title:"Animals" ~text:"With horns" (Cache.get_or_set front_page () (fun () -> posts))

(* A browser that has this page gets a 304, and the page is not made. The tag names all
   that it depends on. If the layout showed who is logged in, the user would be a part
   of it too. *)
let show req =
  match find (param "slug" req) with
  | None -> not_found ()
  | Some post ->
    Conditional.respond req
      ~etag:(Etag.weak [ string_of_int post.revision; release ])
      (fun () -> page ~title:post.title ~text:post.text [])

let () =
  start
  @@ logger
  @@ static assets
  @@ compress
  @@ etag
  @@ router
       (get "/" home
       :: get "/robots.txt" (file "examples/site/robots.txt")
       :: scope "/posts"
            (* Browsers may show a post for a minute without asking, a CDN for ten. *)
            [ cache_control (Cache_control.public ~s_maxage:600 60) ]
            [ get "/:slug" show ])
