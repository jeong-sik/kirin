type category = Zero | One | Two | Few | Many | Other

(* Languages that say "a million of ..." have a form for whole millions. *)
let is_whole_millions n = n <> 0 && n mod 1_000_000 = 0

let ends_in_one n = n mod 10 = 1 && n mod 100 <> 11

let ends_in_two_to_four n =
  let last = n mod 10 and last_two = n mod 100 in
  2 <= last && last <= 4 && not (12 <= last_two && last_two <= 14)

let for_locale locale =
  let rule =
    match String.split_on_char '-' (String.lowercase_ascii locale) with
    | ( "bm" | "bo" | "dz" | "id" | "ig" | "ii" | "ja" | "jv" | "km" | "ko" | "lo" | "ms" | "my"
      | "sg" | "su" | "th" | "to" | "vi" | "wo" | "yo" | "zh" )
      :: _ ->
      Some (fun _ -> Other)
    | ( "af" | "an" | "az" | "bg" | "ce" | "da" | "de" | "dv" | "ee" | "el" | "en" | "eo" | "et"
      | "eu" | "fi" | "fo" | "fy" | "gl" | "ha" | "hu" | "ia" | "io" | "ka" | "kk" | "kl" | "ks"
      | "ku" | "ky" | "lb" | "lg" | "ml" | "mn" | "mr" | "nb" | "nd" | "ne" | "nl" | "nn" | "no"
      | "nr" | "ny" | "om" | "or" | "os" | "ps" | "rm" | "sc" | "sd" | "sn" | "so" | "sq" | "ss"
      | "st" | "sv" | "sw" | "ta" | "te" | "tk" | "tn" | "tr" | "ts" | "ug" | "ur" | "uz" | "ve"
      | "vo" | "xh" | "yi" )
      :: _ ->
      Some (fun n -> if n = 1 then One else Other)
    (* Portugal counts like Spain, the other Portuguese locales like France. *)
    | "pt" :: "pt" :: _ | ("ca" | "es" | "it") :: _ ->
      Some (fun n -> if n = 1 then One else if is_whole_millions n then Many else Other)
    | ("fr" | "pt") :: _ ->
      Some (fun n -> if n = 0 || n = 1 then One else if is_whole_millions n then Many else Other)
    | ("be" | "ru" | "uk") :: _ ->
      Some (fun n -> if ends_in_one n then One else if ends_in_two_to_four n then Few else Many)
    | "pl" :: _ ->
      Some (fun n -> if n = 1 then One else if ends_in_two_to_four n then Few else Many)
    | ("cs" | "sk") :: _ ->
      Some (function 1 -> One | 2 | 3 | 4 -> Few | _ -> Other)
    | "ar" :: _ ->
      Some
        (function
        | 0 -> Zero
        | 1 -> One
        | 2 -> Two
        | n ->
          let last_two = n mod 100 in
          if last_two >= 11 then Many else if last_two >= 3 then Few else Other)
    | _ -> None
  in
  Option.map (fun rule count -> rule (abs count)) rule
