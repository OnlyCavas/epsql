module Transport = Epsql_wire.Transport
module Dsl = Epsql_dsl

type t = { tr : Transport.t }

type error =
  | Auth_failed of string
  | Password_required
  | Retry_requested
  | Unsupported_auth of string
  | Connection_failed of string

val error_to_string : error -> string
val send : Dsl.Sql.stmt -> t -> t
val read : t -> Epsql_wire.Result.response

val connect :
  sw:Eio.Switch.t -> env:Transport.env -> Config.t -> (t, error) result

val close : t -> unit

val with_connect :
  env:Transport.env -> Config.t -> (t -> 'a) -> ('a, error) result
