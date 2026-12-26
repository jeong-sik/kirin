(** A shopping list on a page. Items can be added, changed and deleted, with htmx and
    without JavaScript.

    dune exec examples/shopping_list/main.exe

    [views.ml] has the page, [shopping_list.ml] the handlers, [items.ml] the items, and
    [test_shopping_list.ml] uses the page like a browser. *)

let () =
  Kirin.start ?port:(Option.bind (Sys.getenv_opt "PORT") int_of_string_opt)
  @@ Kirin.logger
  @@ Shopping_list.app ()
