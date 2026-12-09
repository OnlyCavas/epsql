module Conn = Epsql_wire.Conn
module Wire = Epsql_wire.Message

let ( let* ) = Result.bind

type error =
  | Auth_failed of string
  | Password_required
  | Retry_requested
  | Unsupported_auth of string
  | Connection_failed of string

let error_to_string = function
  | Password_required ->
      "the server requires a password but none was configured"
  | Auth_failed msg -> "authentication failed: " ^ msg
  | Unsupported_auth m -> "unsupported authentication method: " ^ m
  | Connection_failed msg -> "connection failed: " ^ msg
  | _ -> "connection ended abruptly"

type t = { sasl : Sasl.t }

let make ~(http : Http_provider.t) () = { sasl = Sasl.make ~http () }
let get_password opt = opt |> Option.to_result ~none:Password_required

let rec authenticate ({ sasl } as t) (cfg : Config.t) (conn : Conn.t) =
  match conn |> Conn.read_message |> Wire.decode with
  | Authentication AuthOk -> Ok ()
  | Authentication AuthClearPassword ->
      let* password = get_password cfg.password in
      Conn.send (Wire.Password password) conn;
      authenticate t cfg conn
  | Authentication (AuthMD5Password salt) ->
      let* pw = get_password cfg.password in
      let payload = Md5_auth.make { user = cfg.user; password = pw; salt } in
      Conn.send (Wire.Password payload) conn;
      authenticate t cfg conn
  | Authentication (AuthSASL mechanisms) -> (
      match
        Sasl.exchange sasl cfg conn mechanisms
        |> Result.map_error (function
          | Sasl.Password_required -> Password_required
          | Sasl.Client_secret_required ->
              Auth_failed "missing client secret from oauth configuration"
          | Sasl.Auth_failed _ | Sasl.Retry_requested -> Retry_requested
          | Sasl.InvalidConfig msg -> Auth_failed msg)
      with
      | Ok `Authenticated -> Ok ()
      | Ok `Awaiting -> authenticate t cfg conn
      | Error _ as e -> e)
  | Authentication auth ->
      Error (Unsupported_auth (Wire.string_of_backend_auth auth))
  | ErrorResponse e -> Error (Auth_failed e.message)
  | _ -> authenticate t cfg conn
