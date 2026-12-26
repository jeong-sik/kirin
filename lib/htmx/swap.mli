(** What htmx does with an answer: the words of
    {{:https://htmx.org/attributes/hx-swap/}hx-swap}. *)

(** What a part of an answer can do with its target, see {!Kirin_htmx.swap_oob}. *)
type part =
  [ `Inner_html  (** It takes the place of what is inside of the target. *)
  | `Outer_html  (** It takes the place of the target. *)
  | `Before_begin  (** It comes in front of the target. *)
  | `After_begin  (** It becomes the first thing inside of the target. *)
  | `Before_end  (** It becomes the last thing inside of the target. *)
  | `After_end  (** It comes after the target. *)
  | `Delete  (** The target goes, whatever is in the answer. *) ]

(** What a whole answer can do. htmx does [`Inner_html] unless told otherwise. *)
type t =
  [ part
  | `Text_content  (** Like [`Inner_html], but no element is read in it. *)
  | `None  (** Nothing. Parts with {!Kirin_htmx.swap_oob} still find their targets. *) ]

type edge = [ `Top | `Bottom ]

type modifier =
  [ `Swap_after of float
    (** So many seconds between the answer and the change of the page, for an animation of
        what goes ([htmx-swapping]). *)
  | `Settle_after of float
    (** So many seconds between the change and the end of it, for an animation of what comes
        ([htmx-settling]). It is 0.02 unless told otherwise. *)
  | `Transition  (** The change is a view transition of the browser. *)
  | `Ignore_title  (** A [title] in the answer does not become that of the page. *)
  | `Scroll of edge  (** Scrolls the target to its top or bottom. *)
  | `Show of edge  (** Scrolls the page until the top or bottom of the target can be seen. *)
  ]

(** The value of [hx-swap]. *)
val to_string : ?modifiers:modifier list -> t -> string
