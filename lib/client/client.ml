module Dsl = Epsql_dsl
module Transport = Epsql_wire.Transport
module Wire = Epsql_wire.Message

let ( let* ) = Result.bind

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
let get_password opt = opt |> Option.to_result ~none:Password_required

let read_auth tr =
  match tr |> Transport.read_message |> Wire.decode with
  | Authentication auth -> Ok auth
  | ErrorResponse err -> Error (Auth_failed (Wire.string_of_error err))
  | _ -> Error (Auth_failed "unexpected message during SASL")

let sasl_exchange (cfg : Config.t) tr mechanisms =
  let* password = get_password cfg.password in
  let* mechanism =
    Scram.pick_mechanism mechanisms
    |> Option.to_result
         ~none:(Auth_failed "unsupported authentication algorithm")
  in
  let state, payload = Scram.start ~user:cfg.user ~password () in
  Transport.send (Wire.SASL (Initial { mechanism; payload })) tr;
  let* server_first, expected_server_sig =
    match read_auth tr with
    | Ok (AuthSASLContinue payload) ->
        Scram.handle_server_first state cfg.user payload
        |> Result.map_error (fun e -> Auth_failed (Scram.error_to_string e))
    | Ok _ -> Error (Auth_failed "expected SASLContinue")
    | Error e -> Error e
  in
  Transport.send (Wire.SASL (Message server_first)) tr;
  let* server_final =
    match read_auth tr with
    | Ok (AuthSASLFinal payload) ->
        Scram.handle_server_final payload expected_server_sig
        |> Result.map_error (fun e -> Auth_failed (Scram.error_to_string e))
    | Ok _ -> Error (Auth_failed "expected SASLContinue")
    | Error e -> Error e
  in
  Ok ()

let rec authenticate (cfg : Config.t) tr =
  match tr |> Transport.read_message |> Wire.decode with
  | Authentication AuthOk -> Ok ()
  | Authentication AuthClearPassword ->
      let* password = get_password cfg.password in
      Transport.send (Wire.Password password) tr;
      authenticate cfg tr
  | Authentication (AuthMD5Password salt) -> (
      match cfg.password with
      | None -> Error Password_required
      | Some pw ->
          let payload =
            Md5_auth.make { user = cfg.user; password = pw; salt }
          in
          Transport.send (Wire.Password payload) tr;
          authenticate cfg tr)
  | Authentication (AuthSASL mechanisms) ->
      let* () = sasl_exchange cfg tr mechanisms in
      authenticate cfg tr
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
