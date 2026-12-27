type 'ctx t = {
  shape : Shape.t;
  query : ('ctx, unit) Output.obj;
  mutation : ('ctx, unit) Output.obj option;
  subscriptions : 'ctx Output.subscription_field list;
}

let query_name = "Query"
let mutation_name = "Mutation"

let make ?mutations ?subscriptions fields =
  let query = Output.root query_name fields in
  let mutation = Option.map (Output.root mutation_name) mutations in
  let rec shape =
    lazy
      (Shape.describe ~query ~mutation ~subscriptions ~introspection:(Lazy.force introspection))
  and introspection = lazy (Introspection.fields shape) in
  let shape = Lazy.force shape in
  Well_formed.check shape;
  { shape;
    query = Output.root query_name (fields @ Lazy.force introspection);
    mutation;
    subscriptions = Option.value subscriptions ~default:[] }
