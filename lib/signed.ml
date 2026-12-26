type key = Signed_text.key
type t = Signed_text.t

let key = Signed_text.key

(* It is a part of what is signed. Another format needs another name. *)
let make ~key ~valid_for purpose =
  Signed_text.make ~kind:"kirin signed value 1" ~key ~valid_for purpose

let sign ?clock t value =
  Signed_text.write ?clock t
    (Base64.encode_string ~pad:false ~alphabet:Base64.uri_safe_alphabet value)

let verify ?clock t text =
  Result.bind (Signed_text.read ?clock t text) (fun (_, encoded) ->
    Base64.decode ~pad:false ~alphabet:Base64.uri_safe_alphabet encoded
    |> Result.map_error (fun (`Msg _) -> `Invalid))
