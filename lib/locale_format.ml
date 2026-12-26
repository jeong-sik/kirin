(* These spaces keep a number and its unit on one line. *)
let no_break_space = "\u{a0}"
let narrow_no_break_space = "\u{202f}"

(* Invisible marks for text that runs from right to left. *)
let left_to_right_mark = "\u{200e}"
let right_to_left_mark = "\u{200f}"

type t = {
  group : string;  (* between groups of three digits *)
  grouped_from : int;  (* the number of digits that get groups *)
  decimal : string;
  minus : string;
  symbols : (string * string) list;  (* of currencies not shown by their code *)
  space : string;  (* between a symbol and the number; a code always has one *)
  layout : minus:string -> symbol:string -> space:string -> string -> string;
  date : year:int -> month:int -> day:int -> string;
}

(* {1 Money} *)

let symbol_first ~minus ~symbol ~space number = minus ^ symbol ^ space ^ number
let symbol_last ~minus ~symbol ~space number = minus ^ number ^ space ^ symbol
let symbol_before_minus ~minus ~symbol ~space number = symbol ^ space ^ minus ^ number

let right_to_left ~minus ~symbol ~space number =
  right_to_left_mark ^ symbol_last ~minus ~symbol ~space number

(* The digits after the point: the <fractions> of CLDR 48.1, as in Intl. CLDR 48.0
   differs in one currency: RSD had none there. *)
let fraction_digits = function
  | "ADP" | "AFN" | "ALL" | "BIF" | "BYR" | "CLP" | "COP" | "DJF" | "ESP" | "GNF" | "HUF" | "IDR"
  | "IQD" | "IRR" | "ISK" | "ITL" | "JPY" | "KMF" | "KPW" | "KRW" | "LAK" | "LBP" | "LUF" | "MGA"
  | "MGF" | "MMK" | "MRO" | "PKR" | "PYG" | "RWF" | "SLL" | "SOS" | "STD" | "SYP" | "TMM" | "TRL"
  | "UGX" | "UYI" | "VND" | "VUV" | "XAF" | "XOF" | "XPF" | "YER" | "ZMK" | "ZWD" ->
    0
  | "BHD" | "JOD" | "KWD" | "LYD" | "OMR" | "TND" -> 3
  | "CLF" | "UYW" -> 4
  | _ -> 2

(* {1 Dates} *)

let day_first ?(separator = "/") () ~year ~month ~day =
  Printf.sprintf "%02d%s%02d%s%d" day separator month separator year

let month_first ~year ~month ~day = Printf.sprintf "%02d/%02d/%d" month day year
let iso_8601 ~year ~month ~day = Printf.sprintf "%04d-%02d-%02d" year month day
let korean_date ~year ~month ~day = Printf.sprintf "%d년 %d월 %d일" year month day
let chinese_date ~year ~month ~day = Printf.sprintf "%d年%d月%d日" year month day

(* Years are counted from the death of the Buddha. *)
let thai_date ~year ~month ~day = day_first () ~year:(year + 543) ~month ~day

(* {1 Languages} *)

(* What a reader of any language understands: 1234.5, 12.50 EUR, 2024-12-25. *)
let neutral =
  {
    group = "";
    grouped_from = 4;
    decimal = ".";
    minus = "-";
    symbols = [];
    space = no_break_space;
    layout = symbol_last;
    date = iso_8601;
  }

(* 1,234.50 with the symbol in front *)
let english =
  {
    neutral with
    group = ",";
    space = "";
    layout = symbol_first;
    symbols = [ ("USD", "$"); ("EUR", "€"); ("GBP", "£"); ("JPY", "¥"); ("KRW", "₩"); ("CNY", "CN¥") ];
    date = month_first;
  }

(* 1.234,50 with the symbol at the end *)
let german =
  {
    neutral with
    group = ".";
    decimal = ",";
    symbols = english.symbols;
    date = day_first ~separator:"." ();
  }

let american_dollar = ("USD", "US$") :: List.remove_assoc "USD" english.symbols
let asian = ("JPY", "JP¥") :: List.remove_assoc "JPY" american_dollar

let of_locale locale =
  match String.lowercase_ascii locale with
  | "en-us" -> english
  (* Unlike in CLDR: 01/05/2024 would be another day to readers outside of the United States. *)
  | "en" -> { english with date = iso_8601 }
  | "ko" | "ko-kr" -> { english with symbols = asian; date = korean_date }
  | "ja" | "ja-jp" ->
    let symbols =
      [ ("USD", "$"); ("EUR", "€"); ("GBP", "£"); ("JPY", "￥"); ("KRW", "₩");
        ("CNY", "元" ^ no_break_space) ]
    in
    { english with symbols; date = chinese_date }
  | "zh" | "zh-cn" | "zh-hans" | "zh-hans-cn" ->
    { english with symbols = ("CNY", "¥") :: List.remove_assoc "CNY" asian; date = chinese_date }
  | "th" | "th-th" -> { english with symbols = american_dollar; date = thai_date }
  | "de" | "de-de" -> german
  | "es" | "es-es" ->
    { german with grouped_from = 5; symbols = [ ("USD", "US$"); ("EUR", "€") ]; date = day_first () }
  | "it" | "it-it" ->
    { german with grouped_from = 5; symbols = [ ("EUR", "€"); ("GBP", "£"); ("CNY", "CN¥") ];
      date = day_first () }
  | "pt" | "pt-br" -> { german with symbols = asian; layout = symbol_first; date = day_first () }
  | "nl" | "nl-nl" ->
    { german with symbols = asian; layout = symbol_before_minus; date = day_first ~separator:"-" () }
  | "vi" | "vi-vn" -> { german with symbols = american_dollar; date = day_first () }
  | "fr" | "fr-fr" ->
    { german with group = narrow_no_break_space;
      symbols = [ ("USD", "$US"); ("EUR", "€"); ("GBP", "£GB"); ("KRW", "₩") ]; date = day_first () }
  | "ru" | "ru-ru" -> { german with group = no_break_space }
  | "uk" | "uk-ua" -> { german with group = no_break_space; symbols = [ ("JPY", "¥") ] }
  | "pl" | "pl-pl" ->
    { german with group = no_break_space; grouped_from = 5; symbols = [ ("EUR", "€") ] }
  | "cs" | "cs-cz" ->
    { german with group = no_break_space; symbols = asian; date = day_first ~separator:". " () }
  | "sk" | "sk-sk" ->
    { german with group = no_break_space; symbols = [ ("EUR", "€") ]; date = day_first ~separator:". " () }
  | "ar" ->
    { english with minus = left_to_right_mark ^ "-"; space = no_break_space; layout = right_to_left;
      symbols = ("GBP", "UK£") :: List.remove_assoc "GBP" asian;
      date = day_first ~separator:(right_to_left_mark ^ "/") () }
  | _ -> neutral

(* {1 Formatting} *)

let with_groups t digits =
  let length = String.length digits in
  if length < t.grouped_from then digits
  else begin
    let out = Buffer.create (2 * length) in
    String.iteri
      (fun i digit ->
        if i > 0 && (length - i) mod 3 = 0 then Buffer.add_string out t.group;
        Buffer.add_char out digit)
      digits;
    Buffer.contents out
  end

(* The number without its sign, with at least [min_fraction] digits after the
   point. *)
let magnitude t ~min_fraction decimal =
  let fraction = Decimal.fraction_part decimal in
  let missing = min_fraction - String.length fraction in
  let fraction = if missing > 0 then fraction ^ String.make missing '0' else fraction in
  let integer = with_groups t (Decimal.integer_part decimal) in
  if fraction = "" then integer else integer ^ t.decimal ^ fraction

let not_finite f = if Float.is_nan f then "NaN" else "∞"

let number ~locale f =
  let t = of_locale locale in
  match Decimal.of_float f with
  | None -> (if f < 0.0 then t.minus else "") ^ not_finite f
  | Some decimal ->
    (if Decimal.is_negative decimal then t.minus else "") ^ magnitude t ~min_fraction:0 decimal

let currency ~locale ~currency f =
  let t = of_locale locale in
  let code = String.uppercase_ascii currency in
  let is_negative, amount =
    match Decimal.of_float f with
    | None -> (f < 0.0, not_finite f)
    | Some decimal ->
      let fraction_digits = fraction_digits code in
      let decimal = Decimal.round ~fraction_digits decimal in
      (Decimal.is_negative decimal, magnitude t ~min_fraction:fraction_digits decimal)
  in
  let symbol, space =
    match List.assoc_opt code t.symbols with
    | Some symbol -> (symbol, t.space)
    | None -> (code, no_break_space)
  in
  t.layout ~minus:(if is_negative then t.minus else "") ~symbol ~space amount

let date ~locale ~year ~month ~day = (of_locale locale).date ~year ~month ~day
