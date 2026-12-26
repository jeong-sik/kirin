(** How languages write numbers, amounts of money and dates, from CLDR 48.
    Internal to the library: these are the functions [I18n.format_number],
    [I18n.format_currency] and [I18n.format_date]. *)

val number : locale:string -> float -> string
val currency : locale:string -> currency:string -> float -> string
val date : locale:string -> year:int -> month:int -> day:int -> string
