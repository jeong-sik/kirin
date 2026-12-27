let sqlite = "sqlite3"  (* its address is the path of a file *)

(* Whether [uri], read from [text], can be what its author meant. An [@] ends
   the user info. If another one is left, or if something other than a path
   follows the host, a part of the password was taken for something else. *)
let understood text uri =
  let ats = String.fold_left (fun count char -> if char = '@' then count + 1 else count) 0 text in
  let path = Uri.path uri in
  ats = (if Option.is_some (Uri.userinfo uri) then 1 else 0)
  && (Option.is_none (Uri.host uri) || path = "" || String.starts_with ~prefix:"/" path)

let scheme_alone uri = Uri.make ?scheme:(Uri.scheme uri) ()

let of_string text =
  let uri = Uri.of_string text in
  match Uri.scheme uri with
  | Some scheme when scheme = sqlite || understood text uri -> Ok uri
  | Some _ | None ->
    Error
      (Caqti_error.connect_rejected ~uri:(scheme_alone uri)
         (Caqti_error.Msg
            "the address is not of the form scheme://user:password@host:port/name. Special \
             characters in the user name and the password have to be percent-encoded, such as @ \
             as %40 and / as %2F"))

let safe uri =
  let bare uri = Uri.with_fragment (Uri.with_query uri []) None in
  match Uri.scheme uri, Uri.host uri with
  | Some scheme, (Some _ | None) when scheme = sqlite -> bare uri
  | Some _, Some _ when understood (Uri.to_string uri) uri -> bare (Uri.with_userinfo uri None)
  | (Some _ | None), (Some _ | None) -> scheme_alone uri

let to_log uri =
  match Uri.to_string (safe uri) with
  | "" -> ""
  | address -> Printf.sprintf "<%s> " address
