type answer = {
  errors : Yojson.Safe.t list;
  data : Yojson.Safe.t;
}

let to_json { errors; data } : Yojson.Safe.t =
  let data = ("data", data) in
  match errors with
  | [] -> `Assoc [ data ]
  | _ :: _ -> `Assoc [ ("errors", `List errors); data ]

type 'ctx t =
  | Once of ('ctx -> answer)
  | Again_and_again of ('ctx -> (Yojson.Safe.t -> unit) -> unit)

(* One way through the selections. *)
type 'ctx run = {
  ctx : 'ctx;
  mutable noted : Yojson.Safe.t list;  (* the errors, the newest first *)
}

(* [Error ()] is for a value that cannot be null and is not there. Then what is around it is
   not there either, up to the first place that can be null. The error is noted already. *)
type outcome = (Yojson.Safe.t, unit) result

(* The selections are looked at once for each place in the document, and not again for each
   object of a list. What comes out is a function for the values that are found there. *)
type ('ctx, 'a) completer = 'ctx run -> Error.path -> 'a -> outcome

type ('ctx, 'src) step = { key : string; answer : ('ctx, 'src) completer }

let note run path error = run.noted <- Error.to_json ~path error :: run.noted

let answer_of run outcome =
  { errors = List.rev run.noted; data = Result.value outcome ~default:`Null }

(* -- Values -------------------------------------------------------------------------------- *)

let nullable complete run path : _ -> outcome = function
  | None -> Ok `Null
  | Some value -> (
      match complete run path value with
      | Ok _ as json -> json
      | Error () -> Ok `Null)

(* [field] has given this value, and the log says so. The client only sees that something is
   missing. *)
let not_fitting field why run path : outcome =
  Kirin.Logger.error "GraphQL: the value of %s does not fit its type: %s" field why;
  note run path Error.internal;
  Error ()

let leaf field write =
  let what = "the type of " ^ field in
  fun run path value ->
    match Guard.run what (fun () -> write value) with
    (* Null is what a field has without a value, and here is one. *)
    | Some (Ok `Null) -> not_fitting field "it is written as null" run path
    | Some (Ok json) -> Ok json
    | Some (Error why) -> not_fitting field why run path
    | None ->
      note run path Error.internal;
      Error ()

let write_enum name values value =
  match List.find_opt (fun (known : _ Input.enum_value) -> known.value = value) values with
  | Some known -> Ok (`String known.name)
  | None -> Error (name ^ " has no name for it")

let answer_list complete run path items : outcome =
  let rec go index before = function
    | [] -> Ok (`List (List.rev before))
    | item :: rest -> (
        match complete run (Error.Index index :: path) item with
        | Ok json -> go (index + 1) (json :: before) rest
        | Error () -> Error ())
  in
  go 0 [] items

(* After a field without the value that it has to have, the others are not resolved: the
   client would never see them. For a mutation that means that nothing more is changed. *)
let answer_object steps run path src : outcome =
  let rec go before = function
    | [] -> Ok (`Assoc (List.rev before))
    | { key; answer } :: rest -> (
        match answer run (Error.Key key :: path) src with
        | Ok json -> go ((key, json) :: before) rest
        | Error () -> Error ())
  in
  go [] steps

(* -- Types --------------------------------------------------------------------------------- *)

(* What is selected for the objects of a union or an interface that have been there. To look
   ahead at all that there could be would take as long as there are types, once more for each
   level of the document. *)
type 'ctx planned = Planned : 'src Type.Id.t * ('ctx, 'src) step list -> 'ctx planned

let rec find_plan :
    type ctx src. src Type.Id.t -> ctx planned list -> (ctx, src) step list option =
 fun id plans ->
  match plans with
  | [] -> None
  | Planned (known, steps) :: rest -> (
      match Type.Id.provably_equal known id with
      | Some Type.Equal -> Some steps
      | None -> find_plan id rest)

(* Two unions can look the same to the compiler, see {!Kirin_graphql.abstract_value}. *)
let is_one_of (abstract : _ Output.abstract) (obj : _ Output.obj) =
  List.exists
    (fun (Output.Member member) -> Option.is_some (Type.Id.provably_equal member.id obj.id))
    abstract.members

(* The arguments have been read before, to see whether they fit. *)
let read_arguments field args given =
  Guard.run ("the type of an argument of " ^ field) (fun () ->
    match Input.read_all args given with
    | Ok apply -> apply
    | Error { at; what } -> failwith (Input.place "" at ^ " was accepted before, and now " ^ what))

let rec completer :
    type ctx a. string -> (ctx, a) Output.typ -> Selection.t list -> (ctx, a) completer =
 fun field typ below ->
  match typ with
  | Non_null typ -> present field typ below
  | Scalar _ -> nullable (present field typ below)
  | Enum _ -> nullable (present field typ below)
  | Object _ -> nullable (present field typ below)
  | Abstract _ -> nullable (present field typ below)
  | List _ -> nullable (present field typ below)

(* For a value that is not null. *)
and present :
    type ctx a. string -> (ctx, a option) Output.typ -> Selection.t list -> (ctx, a) completer =
 fun field typ below ->
  match typ with
  | Scalar { write; _ } -> leaf field write
  | Enum { name; values; _ } -> leaf field (write_enum name values)
  | Object obj -> answer_object (steps_of obj below)
  | Abstract abstract ->
    let plans = ref [] in
    fun run path (Output.Abstract_value (obj, src)) -> (
        match find_plan obj.id !plans with
        | Some steps -> answer_object steps run path src
        | None when is_one_of abstract obj ->
          let steps = steps_of obj below in
          plans := Planned (obj.id, steps) :: !plans;
          answer_object steps run path src
        | None ->
          not_fitting field (Printf.sprintf "%s is not one of %s" obj.name abstract.name) run path)
  | List item -> answer_list (completer field item below)
  | Non_null typ ->
    let complete = present field typ below in
    fun run path value -> complete run path (Some value)

and steps_of : type ctx src. (ctx, src) Output.obj -> Selection.t list -> (ctx, src) step list =
 fun obj below ->
  let fields = Lazy.force obj.fields in
  List.map
    (fun (selected : Selection.field) ->
      if String.equal selected.name Shape.typename.name then
        { key = selected.key; answer = (fun _ _ _ -> Ok (`String obj.name)) }
      else
        let has_name (Output.Field { name; _ }) = String.equal name selected.name in
        step_of obj.name (List.find has_name fields) selected)
    (Selection.fields_of obj.name below)

and step_of :
    type ctx src. string -> (ctx, src) Output.field -> Selection.field -> (ctx, src) step =
 fun obj (Field { name; typ; args; resolve; result; _ }) { key; arguments; below; _ } ->
  let field = obj ^ "." ^ name in
  let complete = completer field typ below in
  let wants = Selection.wants below in
  let call =
    match read_arguments field args arguments with
    | Some apply ->
      fun ctx src -> Guard.run field (fun () -> result (apply (resolve { ctx; wants } src)))
    | None -> fun _ _ -> None
  in
  let failed run path error : outcome =
    note run path error;
    if Output.is_nullable typ then Ok `Null else Error ()
  in
  { key;
    answer =
      (fun run path src ->
        match call run.ctx src with
        | Some (Ok value) -> complete run path value
        | Some (Error error) -> failed run path error
        | None -> failed run path Error.internal) }

(* -- Operations ---------------------------------------------------------------------------- *)

let once steps ctx =
  let run = { ctx; noted = [] } in
  answer_of run (answer_object steps run [] ())

let subscribe :
    type ctx.
    ctx Output.subscription_field -> Selection.field -> ctx -> (Yojson.Safe.t -> unit) -> unit =
 fun (Subscription_field { name; typ; args; resolve; _ }) { key; arguments; below; _ } ->
  let field = Shape.subscription_name ^ "." ^ name in
  let path = [ Error.Key key ] in
  let complete = completer field typ below in
  let wants = Selection.wants below in
  let apply = read_arguments field args arguments in
  fun ctx send ->
    (* When the client cannot be reached, that is no fault of the resolver, even when it has
       caught the exception. *)
    let lost = ref None in
    let check_lost () =
      Option.iter (fun (exn, backtrace) -> Printexc.raise_with_backtrace exn backtrace) !lost
    in
    let send json =
      try send json
      with exn ->
        let backtrace = Printexc.get_raw_backtrace () in
        lost := Some (exn, backtrace);
        Printexc.raise_with_backtrace exn backtrace
    in
    let send_event value =
      let run = { ctx; noted = [] } in
      let outcome = complete run path value in
      let data = Result.map (fun json -> `Assoc [ (key, json) ]) outcome in
      send (to_json (answer_of run data))
    in
    let result =
      match apply with
      | None -> Error Error.internal
      | Some apply -> (
          match apply (resolve { ctx; wants }) send_event with
          | result -> result
          | exception exn ->
            let backtrace = Printexc.get_raw_backtrace () in
            check_lost ();
            Guard.failed field exn backtrace;
            Error Error.internal)
    in
    check_lost ();
    match result with
    | Ok () -> ()
    | Error error -> send (Error.answer ~path error)

(* What is asked for here is there: [Validation] has looked it up. *)
let prepare (schema : _ Schema.t) (kind : Graphql_parser.optype) selections =
  match kind with
  | Query -> Once (once (steps_of schema.query selections))
  | Mutation -> Once (once (steps_of (Option.get schema.mutation) selections))
  | Subscription ->
    let selected = List.hd (Selection.fields_of Shape.subscription_name selections) in
    let has_name (Output.Subscription_field { name; _ }) = String.equal name selected.name in
    Again_and_again (subscribe (List.find has_name schema.subscriptions) selected)
