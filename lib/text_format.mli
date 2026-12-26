(** Kinds of text that {!Schema.string} can ask for. *)

type t =
  | Email
      (** What browsers accept in [<input type="email">], with at least one dot
          in the domain. Whether the address exists, only a mail to it tells. *)
  | Uuid  (** In lower or upper case. *)
  | Http_url  (** An absolute [http] or [https] URL, without spaces. *)
  | Date  (** A day that exists, as [2024-02-29]. *)
  | Date_time
      (** An instant as RFC 3339 writes it, with its offset:
          [2024-12-25T10:30:00Z], [2024-12-25T10:30:00.5+09:00]. The day has to
          exist. A leap second, [23:59:60] in UTC, is accepted. *)

(** The name of the format in JSON Schema. *)
val name : t -> string

(** Whether the whole of the text, which has to be UTF-8, is of this kind. *)
val matches : t -> string -> bool
