(** A schema whose types fit together, with everything that is needed to check a document
    and to run it. Nothing in it changes any more. *)

type 'ctx t = private {
  shape : Shape.t;
  query : ('ctx, unit) Output.obj;  (** With the fields of {!Introspection}. *)
  mutation : ('ctx, unit) Output.obj option;
  subscriptions : 'ctx Output.subscription_field list;
}

(** @raise Invalid_argument as {!Kirin_graphql.schema} says. *)
val make :
  ?mutations:('ctx, unit) Output.field list ->
  ?subscriptions:'ctx Output.subscription_field list ->
  ('ctx, unit) Output.field list ->
  'ctx t
