module Wire = Message

type error =
  | Connection_failed of string
  | Malformed_hostname
  | Tls_error of string

val error_to_string : error -> string

type t = {
  flow : Eio.Flow.two_way_ty Eio.Resource.t;
  reader : Eio.Buf_read.t;
  channel_binding : string option;
  close_fd : unit -> unit;
}

type env = {
  net : [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
}

val env_of_eio :
  < clock : float Eio.Time.clock_ty Eio.Time.clock
  ; net : [ `Generic | `Unix ] Eio.Net.ty Eio.Net.t
  ; .. > ->
  env

val read_message : t -> char * bytes
val wait_ready : t -> unit
val send : Wire.front_message -> t -> unit
val send_all : Wire.front_message list -> t -> unit
val send_sql : string -> t -> unit
val send_stmt : string -> string option list -> t -> unit
val read_response : t -> Result.response

type connect_opts = { host : string; port : int; tls : bool }

val make :
  close_fd:(unit -> unit) ->
  ?channel_binding:string ->
  Eio.Flow.two_way_ty Eio.Resource.t ->
  t

val create :
  sw:Eio__.Std.Switch.t -> env:env -> connect_opts -> (t, error) result

val close : t -> unit
