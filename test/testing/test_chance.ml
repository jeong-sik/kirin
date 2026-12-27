(* What is left to chance is the same in every run. *)

module T = Kirin_testing
module Client = Kirin_client

let home = "http://localhost"

(* When a client asks a server that always says "later". The sixth pause fits into the time
   for the whole call or not, so with other numbers there are six requests or seven. *)
let requests make_client =
  T.run @@ fun t ->
  let times = ref [] in
  let later _req =
    times := T.now t :: !times;
    Kirin.with_status `Service_unavailable (Kirin.text "later")
  in
  T.serve t home later;
  ignore (T.ok (Client.get (make_client t) home ~retries:6));
  !times

let own_client t =
  Client.create ~sw:(T.switch t) ~env:(T.env t) ~network:(T.network t) ~trust:(T.trust t)
    ~random:(T.random t) ()

let tries () =
  let check name make_client =
    let first = requests make_client in
    for _ = 1 to 50 do
      Alcotest.(check (list (float 0.))) name first (requests make_client)
    done
  in
  check "a client" T.client;
  check "a visitor" T.visitor;
  check "the client of an application" own_client

let numbers () =
  let hundred () = T.run (fun t -> List.init 100 (fun _ -> T.random t 5.)) in
  let numbers = hundred () in
  Alcotest.(check (list (float 0.))) "the same ones" numbers (hundred ());
  Alcotest.(check int) "each is another one" 100 (List.length (List.sort_uniq compare numbers));
  Alcotest.(check bool) "up to the limit" true
    (List.for_all (fun number -> 0. <= number && number <= 5.) numbers);
  Alcotest.(check bool) "all of the room is used" true
    (List.exists (fun number -> number < 1.) numbers
    && List.exists (fun number -> number > 4.) numbers)

let tests = [ "further tries", `Quick, tries; "the numbers", `Quick, numbers ]
