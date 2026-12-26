module Target = Kirin_http.Target

let own_machine = "localhost"

(* The names that [text] in the list of a program stands for. *)
let names_of text =
  let name = String.lowercase_ascii text in
  let is_name =
    Target.is_authority name
    && String.equal (Origin.host_name name) name
    (* A host could have one in its name, but whoever writes it means a wildcard. *)
    && not (String.contains name '*')
  in
  if not is_name then invalid_arg (Printf.sprintf "Kirin.hosts: %S is not the name of a host" text);
  if String.equal name own_machine then Origin.loopback_names else [ name ]

(* RFC 9110, section 15.5.20. *)
let misdirected = `Code 421

let refuse host =
  let why = "This server does not answer for this host" in
  let host = Option.fold host ~none:"none" ~some:Fun.id in
  Exchange.refused (Exchange.current ()) (Printf.sprintf "%s (host: %s)" why host);
  Response.problem misdirected ~detail:(why ^ ".")

let only names =
  if names = [] then invalid_arg "Kirin.hosts: a server without a name answers nobody";
  let names = List.concat_map names_of names in
  let is_ours host = List.mem (Origin.host_name (String.lowercase_ascii host)) names in
  fun handler req ->
    match Request.host req with
    | Some host when is_ours host -> handler req
    | (Some _ | None) as host -> refuse host
