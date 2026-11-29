module Transport = Epsql_wire.Transport
module Wire = Epsql_wire.Message

let ( let* ) = Result.bind

type auth_status = [ `Authenticated | `Awaiting ]
type error = Password_required | Auth_failed of string | Retry_requested

type handler =
  Config.t -> Transport.t -> string list -> (auth_status, error) result

let handlers : (string, handler) Hashtbl.t = Hashtbl.create 4
let get_password opt = opt |> Option.to_result ~none:Password_required

let register mechs (h : handler) =
  List.iter (fun x -> Hashtbl.replace handlers x h) mechs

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

let scram_exchange (cfg : Config.t) (tr : Transport.t) mechanisms =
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
    | Ok _ -> Error (Auth_failed "expected SASLContinue message")
    | Error _ as e -> e
  in
  Transport.send (Wire.SASL (Message server_first)) tr;
  let* server_final =
    match read_auth tr with
    | Ok (AuthSASLFinal payload) ->
        Scram.handle_server_final payload expected_server_sig
        |> Result.map_error (fun e -> Auth_failed (Scram.error_to_string e))
    | Ok _ -> Error (Auth_failed "expected SASLContinue message")
    | Error _ as e -> e
  in
  Ok `Awaiting

let oauth_discover (ctx : Oauth.t) (tr : Transport.t) =
  let* _, ack =
    match read_auth tr with
    | Ok (AuthSASLContinue payload) ->
        Oauth.handle_server_first payload
        |> Result.map_error @@ fun e -> Auth_failed (Oauth.error_to_string e)
    | Ok _ -> Error (Auth_failed "expected SASLContinue message")
    | Error _ as e -> e
  in
  Transport.send (Wire.SASL (Message ack)) tr;
  ctx.token <- Oauth.get_token ();
  Error Retry_requested (*postgres terminates the current socket*)

let oauth_verify (tr : Transport.t) =
  match read_auth tr with
  | Ok AuthOk -> Ok `Authenticated
  | Ok (AuthSASLContinue _) -> (
      Transport.send (Wire.SASL (Message Oauth.delimiter)) tr;
      match read_auth tr with
      | Error _ as e -> e
      | Ok _ -> Error (Auth_failed "invalid bearer token"))
  | Ok _ -> Error (Auth_failed "unexpected message after bearer token")
  | Error _ as e -> e

let oauth_exchange (ctx : Oauth.t) (cfg : Config.t) (tr : Transport.t)
    mechanisms =
  let* mechanism =
    mechanisms
    |> List.find_opt (String.equal Oauth.plain)
    |> Option.to_result
         ~none:(Auth_failed "expected OAUTH BEARER authentication")
  in
  let payload = Oauth.start ?token:ctx.token () in
  tr |> Transport.send (Wire.SASL (Initial { mechanism; payload }));
  match ctx.token with
  | None -> oauth_discover ctx tr
  | Some _ -> oauth_verify tr

let exchange (cfg : Config.t) tr mechanisms =
  let usable_handlers = List.filter (Hashtbl.mem handlers) mechanisms in
  match usable_handlers with
  | [] ->
      Error
        (Auth_failed "server doesn't suppport any allowed authentication method")
  | m :: _ -> (Hashtbl.find handlers m) cfg tr mechanisms

let () =
  register [ Scram.plus; Scram.plain ] scram_exchange;
  register [ Oauth.plain ] (oauth_exchange (Oauth.create_ctx ()))
