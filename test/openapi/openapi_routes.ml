(** Routes with everything in them that an OpenAPI document of Kirin can have. *)

module Api = Kirin.Api
module Auth = Kirin_auth.Auth
module Schema = Kirin.Schema

let author =
  Schema.(
    named "Author"
      (obj ~additional:false
         (let+ name =
            field "name" ~description:"As it is on the cover." (string ~min_length:1 ~max_length:80 ())
          and+ email = optional_field "email" (string ~format:`Email ())
          and+ site = optional_field "site" (string ~format:`Http_url ())
          and+ born = optional_field "born" (nullable (string ~format:`Date ())) in
          (name, email, site, born))))

type chapter = { title : string; below : chapter list }

let chapter =
  Schema.(
    recursive "Chapter" (fun chapter ->
      obj
        (let+ title = field "title" (string ())
         and+ below = field ~default:[] "below" (list chapter) in
         { title; below })))

type edition = Paper of { pages : int } | Sound of { hours : float }

let edition =
  Schema.(
    tagged "kind"
      [
        ("paper", let+ pages = field "pages" (int ~minimum:1 ~maximum:5000 ~multiple_of:2 ()) in Paper { pages });
        ( "sound",
          let+ hours = field "hours" (float ~exclusive_minimum:0. ~exclusive_maximum:100. ~multiple_of:0.5 ()) in
          Sound { hours } );
      ])

let book =
  Schema.(
    named "Book"
      (obj
         (let+ id = field "id" (string ~format:`Uuid ())
          and+ isbn = optional_field "isbn" (string ~pattern:"^[0-9]{13}$" ())
          and+ written_by = field "written_by" (list ~min_items:1 ~max_items:9 ~unique_items:true author)
          and+ chapters = field ~default:[] "chapters" (list chapter)
          and+ edition = field "edition" edition
          and+ price = optional_field "price" (any_of [ map (fun _ -> Ok 0.) (const (`String "free")); float ~minimum:0. ~maximum:1e6 () ])
          and+ added_at = field "added_at" (string ~format:`Date_time ())
          and+ notes = optional_field "notes" json in
          (id, isbn, written_by, chapters, edition, price, added_at, notes))))

let id = Api.path Schema.(field "id" ~description:"Of a book." (string ~format:`Uuid ()))

(** {1 Who asks} *)

let nobody _ = Error Auth.Unknown
let token : unit Auth.check = Auth.bearer nobody
let token_or_key = Auth.first [ token; Auth.api_key nobody ]
let cart = Api.custom ~credentials:[ Cookie "cart" ] (fun continue -> continue ())

(** {1 The routes} *)

let no_content _ _req = Kirin.empty `No_content
let deleted = Api.empty ~description:"It is gone." `No_content

let books =
  [
    Api.get "/" ~summary:"Finds books" ~description:"The newest ones come first." ~tags:[ "books" ] ~id:"find_books"
      (Api.query
         Schema.(
           let+ _ = optional_field "words" (list ~max_items:5 (string ()))
           and+ _ = optional_field "price" (obj (field "at_most" (float ())))
           and+ _ = field ~default:20 ~description:"At most so many." "limit" (int ~minimum:1 ~maximum:100 ()) in
           ()))
      ~answers:[ Api.answer `OK (Schema.list book) ]
      no_content;
    Api.post "/" ~tags:[ "books"; "for librarians" ]
      Api.(
        let+ () = Auth.input token_or_key
        and+ _ = json book in
        ())
      ~answers:[ Api.answer ~description:"With its new id." `Created book; Api.problem `Conflict ]
      no_content;
    Api.get "/:id" id
      ~answers:
        [ Api.answer `OK book; Api.empty `Not_modified; Api.problem ~description:"There is no such book." `Not_found ]
      no_content;
    Api.route `HEAD "/:id" id ~answers:[ Api.empty `OK ] no_content;
    Api.route `OPTIONS "/:id" id ~answers:[ Api.empty `No_content ] no_content;
    Api.patch "/:id"
      Api.(
        let+ () = Auth.input token
        and+ () = cart
        and+ _ = id
        and+ _ = header Schema.(optional_field "If-Match" (string ()))
        and+ _ = json Schema.(obj (optional_field "price" (nullable (float ())))) in
        ())
      ~answers:[ deleted ] no_content;
    Api.delete "/:id" id ~answers:[ deleted ] no_content;
    Api.put "/:id/cover"
      Api.(
        let+ _ = id
        and+ _ =
          form
            Schema.(
              let+ _ = field "picture" file
              and+ _ = field "languages" (list (string ~min_length:2 ()))
              and+ _ = optional_field "scale" (any_of [ map (fun _ -> Ok 1.) (const (`String "full")); float () ])
              and+ _ = optional_field "others" (list file)
              and+ _ = optional_field "places" (list (obj (field "page" (int ()))))
              and+ _ = optional_field "size" (obj (field "width" (int ()))) in
              ())
        in
        ())
      ~answers:[ deleted ] no_content;
    Api.get "/:id/cover" id
      ~answers:[ Api.data ~content_type:"image/*" `OK; Api.empty (`Code 299) ]
      no_content;
  ]

let others =
  [
    Api.get "/authors/:name"
      Api.(
        let+ _ = path Schema.(field "name" (string ()))
        and+ _ = query Schema.(field "shown" (list (enum [ ("email", ()); ("site", ()) ]))) in
        ())
      ~answers:
        [ Api.answer `OK author; Api.answer `Bad_request Schema.(list (string ())); Api.empty `Unauthorized ]
      no_content;
    Api.post "/login"
      (Api.form
         Schema.(
           let+ _ = field "name" (string ())
           and+ _ = field ~default:[] "roles" (list (string ()))
           and+ _ = optional_field "agreed" (const (`Bool true)) in
           ()))
      ~answers:[ Api.empty `See_other ]
      no_content;
    Api.route `TRACE "/a b/café" Api.nothing ~answers:[ Api.data ~content_type:"message/http" `OK ] no_content;
    (* Not in the document. *)
    Kirin.get "/files/*" (fun _req -> Kirin.empty `No_content);
  ]

let routes = Kirin.scope "/books" [] books @ others

let document =
  Api.to_json ~title:"Books" ~version:"2.0" ~description:"All that a document can have."
    ~servers:[ "https://books.example.com"; "/v2" ] routes
