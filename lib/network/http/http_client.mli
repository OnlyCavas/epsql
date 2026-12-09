type error = Bad_url of string | Tls of string | Timeout | Network of string

type response = {
  status : int;
  headers : (string * string) list;
  body : string;
}

type t = {
  request :
    ?headers:(string * string) list ->
    ?body:string ->
    Http.Method.t ->
    string ->
    (response, error) result;
}

val get :
  t -> ?headers:(string * string) list -> string -> (response, error) result

val of_env :
  ?ca_file:string ->
  ?timeout:float ->
  < net : _ Eio.Net.t ; clock : _ Eio.Time.clock ; .. > ->
  (t, error) result
