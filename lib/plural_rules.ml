type category = Zero | One | Two | Few | Many | Other

let is_between first last n = first <= n && n <= last

(* 1, 21, 31, ..., 101, but not 11 *)
let ends_in_one n = n mod 10 = 1 && n mod 100 <> 11

(* 2-4, 22-24, ..., 102-104, but not 12-14 *)
let ends_in_two_to_four n = is_between 2 4 (n mod 10) && not (is_between 12 14 (n mod 100))

(* 11-19, 111-119, ... *)
let ends_in_teen n = is_between 11 19 (n mod 100)

(* Languages that say "a million of ..." have a form for whole millions. *)
let is_whole_millions n = n <> 0 && n mod 1_000_000 = 0

let slavic ~rest n = if ends_in_one n then One else if ends_in_two_to_four n then Few else rest

let lithuanian n =
  if n mod 10 = 0 || ends_in_teen n then Other else if n mod 10 = 1 then One else Few

(* 1000 to 20,000, 40,000, 60,000, 80,000 and 100,000, also after a larger number *)
let is_cornish_thousands n =
  let thousands = n / 1000 mod 100 in
  n mod 1000 = 0 && (is_between 1 20 thousands || List.mem thousands [ 40; 60; 80 ])
  || n mod 1_000_000 = 100_000

let for_locale locale =
  let rule =
    match String.split_on_char '-' (String.lowercase_ascii locale) with
    | ( "bm" | "bo" | "dz" | "hnj" | "id" | "ig" | "ii" | "ja" | "jbo" | "jv" | "kde" | "kea" | "km"
      | "ko" | "lkt" | "lo" | "ms" | "my" | "nqo" | "osa" | "sah" | "ses" | "sg" | "su" | "th"
      | "to" | "tpi" | "vi" | "wo" | "yo" | "yue" | "zh" ) :: _ ->
      Some (fun _ -> Other)
    | ( "af" | "an" | "asa" | "ast" | "az" | "bal" | "bem" | "bez" | "bg" | "brx" | "ce" | "cgg"
      | "chr" | "ckb" | "da" | "de" | "dv" | "ee" | "el" | "en" | "eo" | "et" | "eu" | "fi" | "fo"
      | "fur" | "fy" | "gl" | "gsw" | "ha" | "haw" | "hu" | "ia" | "ie" | "io" | "jgo" | "jmc"
      | "ka" | "kaj" | "kcg" | "kk" | "kkj" | "kl" | "ks" | "ksb" | "ku" | "ky" | "lb" | "lg"
      | "lij" | "mas" | "mgo" | "ml" | "mn" | "mr" | "nah" | "nb" | "nd" | "ne" | "nl" | "nn"
      | "nnh" | "no" | "nr" | "ny" | "nyn" | "om" | "or" | "os" | "pap" | "ps" | "rm" | "rof"
      | "rwk" | "saq" | "sc" | "sd" | "sdh" | "seh" | "sn" | "so" | "sq" | "ss" | "ssy" | "st"
      | "sv" | "sw" | "syr" | "ta" | "te" | "teo" | "tig" | "tk" | "tn" | "tr" | "ts" | "ug" | "ur"
      | "uz" | "ve" | "vo" | "vun" | "wae" | "xh" | "xog" | "yi" ) :: _ ->
      Some (fun n -> if n = 1 then One else Other)
    | ( "ak" | "am" | "as" | "bho" | "bn" | "csw" | "doi" | "fa" | "ff" | "gu" | "guw" | "hi"
      | "hy" | "kab" | "kn" | "kok" | "ln" | "mg" | "nso" | "pa" | "pcm" | "si" | "ti" | "wa"
      | "zu" ) :: _ ->
      Some (function 0 | 1 -> One | _ -> Other)
    | "tzm" :: _ -> Some (fun n -> if n <= 1 || is_between 11 99 n then One else Other)
    | ("ceb" | "fil") :: _ -> Some (fun n -> match n mod 10 with 4 | 6 | 9 -> Other | _ -> One)
    | ("is" | "mk") :: _ -> Some (fun n -> if ends_in_one n then One else Other)
    (* Portugal counts like Spain, the other Portuguese locales like France. *)
    | "pt" :: "pt" :: _ | ("ca" | "es" | "it" | "lld" | "scn" | "vec") :: _ ->
      Some (fun n -> if n = 1 then One else if is_whole_millions n then Many else Other)
    | ("fr" | "pt") :: _ ->
      Some (fun n -> if n <= 1 then One else if is_whole_millions n then Many else Other)
    | ("he" | "iu" | "naq" | "sat" | "se" | "sma" | "smi" | "smj" | "smn" | "sms") :: _ ->
      Some (function 1 -> One | 2 -> Two | _ -> Other)
    | ("blo" | "cv" | "ksh" | "lag") :: _ -> Some (function 0 -> Zero | 1 -> One | _ -> Other)
    | ("lv" | "prg") :: _ ->
      Some
        (fun n ->
          if n mod 10 = 0 || ends_in_teen n then Zero else if n mod 10 = 1 then One else Other)
    | ("cs" | "sk") :: _ -> Some (function 1 -> One | 2 | 3 | 4 -> Few | _ -> Other)
    | "shi" :: _ -> Some (fun n -> if n <= 1 then One else if n <= 10 then Few else Other)
    | "ro" :: _ ->
      Some
        (fun n ->
          if n = 1 then One else if n = 0 || is_between 1 19 (n mod 100) then Few else Other)
    | ("bs" | "hr" | "sr") :: _ -> Some (slavic ~rest:Other)
    | ("be" | "ru" | "uk") :: _ -> Some (slavic ~rest:Many)
    | "pl" :: _ ->
      Some (fun n -> if n = 1 then One else if ends_in_two_to_four n then Few else Many)
    | "lt" :: _ -> Some lithuanian
    | "sgs" :: _ -> Some (fun n -> if n = 2 then Two else lithuanian n)
    | ("dsb" | "hsb" | "sl") :: _ ->
      Some (fun n -> match n mod 100 with 1 -> One | 2 -> Two | 3 | 4 -> Few | _ -> Other)
    | "gd" :: _ ->
      Some (function 1 | 11 -> One | 2 | 12 -> Two | n -> if is_between 3 19 n then Few else Other)
    | "gv" :: _ ->
      Some (fun n -> match n mod 20 with 1 | 11 -> One | 2 | 12 -> Two | 0 -> Few | _ -> Other)
    | "ga" :: _ ->
      Some
        (function
        | 1 -> One | 2 -> Two | 3 | 4 | 5 | 6 -> Few | 7 | 8 | 9 | 10 -> Many | _ -> Other)
    | "cy" :: _ ->
      Some (function 0 -> Zero | 1 -> One | 2 -> Two | 3 -> Few | 6 -> Many | _ -> Other)
    | "mt" :: _ ->
      Some
        (function
        | 1 -> One
        | 2 -> Two
        | n ->
          if n = 0 || is_between 3 10 (n mod 100) then Few
          else if ends_in_teen n then Many
          else Other)
    | ("ar" | "ars") :: _ ->
      Some
        (function
        | 0 -> Zero
        | 1 -> One
        | 2 -> Two
        | n -> (match n mod 100 with 0 | 1 | 2 -> Other | last -> if last <= 10 then Few else Many))
    | "br" :: _ ->
      Some
        (fun n ->
          match (n / 10 mod 10, n mod 10) with
          | (1 | 7 | 9), _ -> Other  (* 10-19, 70-79 and 90-99 *)
          | _, 1 -> One
          | _, 2 -> Two
          | _, (3 | 4 | 9) -> Few
          | _ -> if is_whole_millions n then Many else Other)
    | "kw" :: _ ->
      Some
        (function
        | 0 -> Zero
        | 1 -> One
        | n -> (
          match n mod 20 with
          | 1 -> Many
          | 2 -> Two
          | 3 -> Few
          | _ -> if is_cornish_thousands n then Two else Other))
    | _ -> None
  in
  Option.map (fun rule count -> rule (abs count)) rule
