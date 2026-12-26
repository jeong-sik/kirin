(** Request module - Incoming HTTP request representation *)

module Body = Kirin_http.Body
module Target = Kirin_http.Target

type params = (string * string) list

type t = {
  meth : Http.Method.t;
  target : Target.t;
  headers : Http.Header.t;
  body : Body.t;
  peer : Eio.Net.Sockaddr.stream;
  set_time_limit : float -> unit;
  fork : 'a. (unit -> 'a) -> 'a Eio.Promise.or_exn;
  timers : Kirin_http.Timers.t option;
  params : params;
  ctx : Hmap.t;
}

let of_connection (r : Kirin_http.Connection.request) =
  {
    meth = r.head.meth;
    target = r.target;
    headers = r.head.headers;
    body = r.body;
    peer = r.peer;
    set_time_limit = r.set_time_limit;
    fork = (fun fn -> r.fork fn);
    timers = r.timers;
    params = [];
    ctx = Hmap.empty;
  }

let loopback = `Tcp (Eio.Net.Ipaddr.V4.loopback, 0)

(* Without a connection there is nothing that a fiber could end with. *)
let run_now fn =
  Eio.Promise.create_resolved (match fn () with value -> Ok value | exception exn -> Error exn)

let make ?(peer = loopback) ?(headers = []) ?(body = "") meth target =
  match Target.parse target with
  | Error e -> invalid_arg (Format.asprintf "Request.make: %S: %a" target Target.pp_error e)
  | Ok (_, target) ->
    {
      meth;
      target;
      headers = Http.Header.of_list headers;
      body = Body.of_string body;
      peer;
      set_time_limit = ignore;
      fork = run_now;
      timers = None;
      params = [];
      ctx = Hmap.empty;
    }

let meth t = t.meth
let peer t = t.peer
let target t = t.target
let path t = t.target.path
let headers t = t.headers
let header name t = Http.Header.get t.headers name

let uri t =
  match t.target.query with
  | None -> Uri.of_string t.target.path
  | Some query -> Uri.of_string (t.target.path ^ "?" ^ query)

(* The body *)

let body t = Body.to_string t.body
let body_source t = Body.source t.body
let set_body_limit n t = Body.set_limit t.body n
let set_time_limit seconds t = t.set_time_limit seconds
let fork fn t = t.fork fn
let timers t = t.timers

(* Parameters *)

let param name t = List.assoc_opt name t.params

let param_exn name t =
  match param name t with
  | Some v -> v
  | None -> failwith ("Missing path parameter: " ^ name)

let query_string t = Option.value t.target.query ~default:""

let query_values name t =
  Seq.filter_map
    (fun (sent, value) -> if String.equal sent name then Some value else None)
    (Urlencoded.fields (query_string t))

let query name t = Option.map fst (Seq.uncons (query_values name t))

let query_all name t = List.of_seq (query_values name t)
let query_fields t = Urlencoded.parse (query_string t)

(* Copies: they share the body *)

let with_meth meth t = { t with meth }
let with_params params t = { t with params }
let ctx t = t.ctx
let with_ctx ctx t = { t with ctx }

(* Reading the body *)

let json_body t = Json.parse (body t)

let form_body t = Urlencoded.parse (body t)
let content_type t = header "content-type" t

let is_json t =
  match content_type t with
  | Some ct -> String.sub ct 0 (min 16 (String.length ct)) = "application/json"
  | None -> false
