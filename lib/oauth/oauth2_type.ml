(* The types of {!Oauth2}, which explains them. *)

type request = {
  meth : [ `GET | `POST ];
  url : string;
  headers : (string * string) list;
  body : string;
}

type http = request -> (int * string, string) result
type client = { id : string; secret : string; redirect_uri : string }

type identity = {
  issuer : string;
  subject : string;
  email : email option;
  name : string option;
  picture : string option;
  claims : Yojson.Safe.t;
}

and email = { address : string; verified : bool }

type tokens = {
  access_token : string;
  refresh_token : string option;
  expires_in : int option;
  scope : string option;
}

type login = { identity : identity; tokens : tokens; return_to : string option }

type error =
  | Denied
  | Not_started
  | Refused of { code : string; description : string option }
  | Unreachable of string
  | Bad_answer of string
  | Bad_id_token of Jwt_text.error
