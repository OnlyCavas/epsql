module Dsl = Epsql_dsl
module Transport = Epsql_wire.Transport
module Wire = Epsql_wire.Message

let ( let* ) = Result.bind

type t = { tr : Transport.t }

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

let channel_binding_to_policy : Config.channel_binding -> Scram.policy =
  function
  | Prefer -> Prefer
  | Require -> Require
  | Disable -> Never

let sasl_exchange (cfg : Config.t) (tr : Transport.t) mechanisms =
  let* password = get_password cfg.password in
  let* binding =
    Scram.select
      ~policy:(cfg.channel_binding |> channel_binding_to_policy)
      ?hash:tr.channel_binding mechanisms
    |> Result.map_error (fun _ ->
        Auth_failed "unsupported authentication algorithm")
  in
  let state, payload = Scram.start ~binding ~user:cfg.user ~password () in
  let mechanism = Scram.mechanism binding in
  tr |> Transport.send (Wire.SASL (Initial { mechanism; payload }));
  let* server_first, expected_server_sig =
    match read_auth tr with
    | Ok (AuthSASLContinue payload) ->
        Scram.handle_server_first ~binding state cfg.user payload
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

let channel_binding_for_tls = function
  | Config.Prefer | Config.Require -> true
  | _ -> false

let connect ~sw ~(env : Transport.env)
    ({ user; database; host; port } as cfg : Config.t) =
  let rec try_connect tls =
    match Transport.create ~sw ~env { host; port; tls } with
    | Error (Connection_failed msg) -> Error (Connection_failed msg)
    | Error Malformed_hostname -> Error (Connection_failed "malformed hostname")
    | Error (Tls_error _) -> try_connect false
    | Ok c -> Ok c
  in
  let* tr = try_connect (cfg.channel_binding |> channel_binding_for_tls) in
  match
    Transport.send (Wire.Startup { user; database }) tr;
    authenticate cfg tr
  with
  | Ok () ->
      Transport.wait_ready tr;
      Ok { tr }
  | Error e ->
      Transport.close tr;
      Error e
  | exception Failure msg ->
      Transport.close tr;
      Error (Connection_failed msg)

let close t = Transport.close t.tr

let with_connect ~(env : Transport.env) cfg (f : t -> 'a) : ('a, error) result =
  Eio.Switch.run @@ fun sw ->
  match connect ~sw ~env cfg with
  | Error e -> Error e
  | Ok conn ->
      Fun.protect ~finally:(fun () -> close conn) (fun () -> Ok (f conn))
