module Dsl = Epsql_dsl
module Transport = Epsql_wire.Transport
module Wire = Epsql_wire.Message

type error =
  | Auth_failed of string
  | Password_required
  | Unsupported_auth of string
  | Connection_failed of string

let error_to_string = function
  | Password_required ->
      "the server requires a password but none was configured"
  | Auth_failed msg -> "authentication failed: " ^ msg
  | Unsupported_auth m -> "unsupported authentication method: " ^ m
  | Connection_failed msg -> "connection failed: " ^ msg

type t = { tr : Transport.t }

let param_of_value value = Some (value |> Dsl.Ast.show_value)

let send (stmt : Dsl.Sql.stmt) t =
  (match stmt.params with
  | [] -> Transport.send_sql stmt.sql t.tr
  | params -> Transport.send_stmt stmt.sql (List.map param_of_value params) t.tr);
  t

let read t = t.tr |> Transport.read_response

let rec authenticate (cfg : Config.t) tr =
  match tr |> Transport.read_message |> Wire.decode with
  | Authentication AuthOk -> Ok ()
  | Authentication AuthClearPassword -> (
      match cfg.password with
      | None -> Error Password_required
      | Some pw ->
          Transport.send (Wire.Password pw) tr;
          authenticate cfg tr)
  | Authentication (AuthMD5Password salt) -> (
      match cfg.password with
      | None -> Error Password_required
      | Some pw ->
          let payload =
            Md5_auth.make { user = cfg.user; password = pw; salt }
          in
          Transport.send (Wire.Password payload) tr;
          authenticate cfg tr)
  | Authentication (AuthSASL a) -> authenticate cfg tr
  | Authentication auth ->
      Error (Unsupported_auth (Wire.string_of_backend_auth auth))
  | _ -> authenticate cfg tr

let connect ({ host; port; user; database } as cfg : Config.t) :
    (t, error) result =
  match Transport.create ~host ~port with
  | exception Unix.Unix_error (e, _, _) ->
      Error (Connection_failed (Unix.error_message e))
  | exception Failure msg -> Error (Connection_failed msg)
  | tr -> (
      let fail err =
        Transport.close tr;
        Error err
      in
      Transport.send (Wire.Startup { user; database }) tr;
      match authenticate cfg tr with
      | Error err -> fail err
      | Ok () ->
          Transport.wait_ready tr;
          Ok { tr })

let close t = Transport.close t.tr
