(* The type alone: {!Kirin_client.response} documents it. *)
type 'body t = {
  status : Http.Status.t;
  headers : Http.Header.t;
  url : Url.t;
  body : 'body;
}
