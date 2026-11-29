module Transport = Epsql_wire.Transport

type auth_status = [ `Authenticated | `Awaiting ]
type error = Password_required | Auth_failed of string | Retry_requested

val exchange :
  Config.t -> Transport.t -> string list -> (auth_status, error) result
