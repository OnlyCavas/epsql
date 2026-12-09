type flow = [ `Flow | `R | `W | `Shutdown | `Close ] Eio.Resource.t

type error =
  | Resolve_failed of string
  | Connect_failed of string
  | Malformed_hostname
  | Tls of string

val error_to_string : error -> string

type t = {
  tcp : sw:Eio.Switch.t -> host:string -> port:int -> (flow, error) result;
  tls :
    host:string ->
    ca_file:string option ->
    flow ->
    (flow * string option, error) result;
}

val make :
  net:[ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  ?timeout:float ->
  unit ->
  t

val of_env :
  < net : [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t
  ; clock : float Eio.Time.clock_ty Eio.Resource.t
  ; .. > ->
  t
