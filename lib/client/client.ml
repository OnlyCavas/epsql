module Dsl = Epsql_dsl
module Transport = Epsql_wire.Transport
module Wire = Epsql_wire.Message

let ( let* ) = Result.bind

type t = { tr : Transport.t }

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

let param_of_value value = Some (value |> Dsl.Ast.show_value)

let send (stmt : Dsl.Sql.stmt) t =
  (match stmt.params with
  | [] -> Transport.send_sql stmt.sql t.tr
  | params -> Transport.send_stmt stmt.sql (List.map param_of_value params) t.tr);
  t

let read t = t.tr |> Transport.read_response
let get_password opt = opt |> Option.to_result ~none:Password_required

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
  | Authentication (AuthSASL mechanisms) -> (
      match
        Sasl.exchange cfg tr mechanisms
        |> Result.map_error @@ fun (x : Sasl.error) ->
           match x with
           | Password_required -> Password_required
           | Auth_failed msg -> Retry_requested
           | Retry_requested -> Retry_requested
      with
      | Ok `Authenticated -> Ok ()
      | Ok `Awaiting -> authenticate cfg tr
      | Error _ as e -> e)
  | Authentication auth ->
      Error (Unsupported_auth (Wire.string_of_backend_auth auth))
  | _ -> authenticate cfg tr

let channel_binding_for_tls = function
  | Config.Prefer | Config.Require -> true
  | _ -> false

let max_attempts = 5

let connect ~sw ~(env : Transport.env)
    ({ user; database; host; port } as cfg : Config.t) =
  let rec try_connect tls =
    match Transport.create ~sw ~env { host; port; tls } with
    | Error (Connection_failed msg) -> Error (Connection_failed msg)
    | Error Malformed_hostname -> Error (Connection_failed "malformed hostname")
    | Error (Tls_error _) -> try_connect false
    | Ok c -> Ok c
  in
  let rec attempt tries =
    let* tr = try_connect (cfg.channel_binding |> channel_binding_for_tls) in
    match
      Transport.send (Wire.Startup { user; database }) tr;
      authenticate cfg tr
    with
    | Ok () ->
        Transport.wait_ready tr;
        Ok { tr }
    | Error Retry_requested when tries > 1 ->
        Transport.close tr;
        attempt (tries - 1)
    | Error Retry_requested ->
        Transport.close tr;
        Error (Auth_failed "too many authentication retries")
    | Error e ->
        Transport.close tr;
        Error e
    | exception Failure msg ->
        Transport.close tr;
        Error (Connection_failed msg)
  in
  attempt max_attempts

let close t = Transport.close t.tr

let with_connect ~(env : Transport.env) cfg (f : t -> 'a) : ('a, error) result =
  Eio.Switch.run @@ fun sw ->
  match connect ~sw ~env cfg with
  | Error e -> Error e
  | Ok conn ->
      Fun.protect ~finally:(fun () -> close conn) (fun () -> Ok (f conn))
