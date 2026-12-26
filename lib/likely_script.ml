let find ~language ~region =
  match language with
  | "abq" -> Some (match region with Some "tr" -> "latn" | _ -> "cyrl")
  | "az" ->
    Some (match region with Some ("iq" | "ir") -> "arab" | Some "ru" -> "cyrl" | _ -> "latn")
  | "bs" | "ff" | "kxv" -> Some "latn"
  | "ha" -> Some (match region with Some ("cm" | "sd") -> "arab" | _ -> "latn")
  | "hak" -> Some (match region with Some "tw" -> "hant" | _ -> "hans")
  | "hi" | "kok" -> Some "deva"
  | "kk" -> Some (match region with Some ("af" | "cn" | "ir" | "mn") -> "arab" | _ -> "cyrl")
  | "ks" -> Some "arab"
  | "ku" ->
    Some
      (match region with
       | Some ("iq" | "ir" | "lb") -> "arab"
       | Some ("am" | "az" | "ge" | "tm") -> "cyrl"
       | _ -> "latn")
  | "ky" -> Some (match region with Some "cn" -> "arab" | Some "tr" -> "latn" | _ -> "cyrl")
  | "lzz" -> Some (match region with Some "ge" -> "geor" | _ -> "latn")
  | "mey" -> Some (match region with Some "sn" -> "latn" | _ -> "arab")
  | "mn" -> Some (match region with Some "cn" -> "mong" | _ -> "cyrl")
  | "ms" -> Some (match region with Some "cc" -> "arab" | _ -> "latn")
  | "nan" -> Some (match region with Some ("mo" | "tw") -> "hant" | _ -> "hans")
  | "pa" -> Some (match region with Some "pk" -> "arab" | _ -> "guru")
  | "pi" ->
    Some
      (match region with
       | Some "in" -> "deva"
       | Some "lk" -> "sinh"
       | Some "mm" -> "mymr"
       | Some "th" -> "thai"
       | _ -> "latn")
  | "pnt" -> Some (match region with Some "ru" -> "cyrl" | Some "tr" -> "latn" | _ -> "grek")
  | "sd" -> Some (match region with Some "in" -> "deva" | _ -> "arab")
  | "shi" -> Some "tfng"
  | "sr" -> Some (match region with Some ("me" | "ro" | "tr") -> "latn" | _ -> "cyrl")
  | "stu" -> Some (match region with Some "cn" -> "tale" | _ -> "lana")
  | "tg" -> Some (match region with Some "pk" -> "arab" | _ -> "cyrl")
  | "ug" -> Some (match region with Some ("kz" | "mn") -> "cyrl" | _ -> "arab")
  | "unr" -> Some (match region with Some "np" -> "deva" | _ -> "beng")
  | "uz" -> Some (match region with Some "af" -> "arab" | Some "cn" -> "cyrl" | _ -> "latn")
  | "vai" -> Some "vaii"
  | "yue" -> Some (match region with Some "cn" -> "hans" | _ -> "hant")
  | "zh" ->
    Some
      (match region with
       | Some
           ( "au" | "bn" | "gb" | "gf" | "hk" | "id" | "mo" | "pa" | "pf" | "ph" | "sr" | "th"
           | "tw" | "us" | "vn" ) ->
         "hant"
       | _ -> "hans")
  | _ -> None
