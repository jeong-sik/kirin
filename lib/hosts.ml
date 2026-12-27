let own_machine = "localhost"

(* An address of IPv6 can be written in several ways. Browsers send the shortest one, other
   clients what somebody has typed. *)
let plain name =
  match String.split_on_char '[' name with
  | [ ""; address ] when String.ends_with ~suffix:"]" address ->
    let address = String.sub address 0 (String.length address - 1) in
    Option.fold (Ip.parse address) ~none:name ~some:(fun ip -> "[" ^ Ip.to_string ip ^ "]")
  | _ -> name

(* The names that [text] in the list of a program stands for. *)
let names_of text =
  let name = String.lowercase_ascii text in
  let has_no_port = String.equal (Origin.host_name name) name in
  if not (Origin.is_host name && has_no_port) then begin
    let is_ascii = String.for_all (fun letter -> Char.code letter < 0x80) text in
    invalid_arg
      (Printf.sprintf "Kirin.hosts: %S is not the name of a host%s" text
         (if is_ascii then "" else ". Browsers send such a name in the form that begins with xn--"))
  end;
  if String.equal name own_machine then Origin.loopback_names else [ plain name ]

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
  let is_ours host = List.mem (plain (Origin.host_name (String.lowercase_ascii host))) names in
  fun handler req ->
    match Request.host req with
    | Some host when is_ours host -> handler req
    | (Some _ | None) as host -> refuse host
