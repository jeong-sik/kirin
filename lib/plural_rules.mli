(** Plural rules for whole numbers, from CLDR 48. Internal to the library:
    [I18n] picks plural forms with them. *)

type category = Zero | One | Two | Few | Many | Other

(** [for_locale locale] is the rule of the language of [locale]: the category
    of every number, by its absolute value. Conditions that only fractions
    meet are left out. [None] if the language is not one of those listed in
    the implementation; [test/intl_tables.ml] has the reference for each of
    them. *)
val for_locale : string -> (int -> category) option
