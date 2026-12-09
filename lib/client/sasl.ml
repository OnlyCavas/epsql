module Conn = Epsql_wire.Conn
module Wire = Epsql_wire.Message

let ( let* ) = Result.bind

type auth_status = [ `Authenticated | `Awaiting ]

type error =
  | Password_required
  | Client_secret_required
  | Auth_failed of string
  | Retry_requested
  | InvalidConfig of string

type handler = Config.t -> Conn.t -> string list -> (auth_status, error) result
type t = { handlers : (string, handler) Hashtbl.t }

let get_password opt = opt |> Option.to_result ~none:Password_required

let read_auth tr =
  match tr |> Conn.read_message |> Wire.decode with
  | Authentication auth -> Ok auth
  | ErrorResponse err -> Error (Auth_failed (Wire.string_of_error err))
  | _ -> Error (Auth_failed "unexpected message during SASL")

let channel_binding_to_policy : Config.channel_binding -> Scram.policy =
  function
  | Prefer -> Prefer
  | Require -> Require
  | Disable -> Never

let scram_exchange (cfg : Config.t) (tr : Conn.t) mechanisms =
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
  tr |> Conn.send (Wire.SASL (Initial { mechanism; payload }));
  let* server_first, expected_server_sig =
    match read_auth tr with
    | Ok (AuthSASLContinue payload) ->
        Scram.handle_server_first ~binding state cfg.user payload
        |> Result.map_error (fun e -> Auth_failed (Scram.error_to_string e))
    | Ok _ -> Error (Auth_failed "expected SASLContinue message")
    | Error _ as e -> e
  in
  Conn.send (Wire.SASL (Message server_first)) tr;
  let* server_final =
    match read_auth tr with
    | Ok (AuthSASLFinal payload) ->
        Scram.handle_server_final payload expected_server_sig
        |> Result.map_error (fun e -> Auth_failed (Scram.error_to_string e))
    | Ok _ -> Error (Auth_failed "expected SASLContinue message")
    | Error _ as e -> e
  in
  Ok `Awaiting

let pick_oauth_grant_type (cfg : Config.t) : (Oauth.auth, error) result =
  let* { grant_type; client_id; client_secret; username; password } =
    cfg.oauth
    |> Option.to_result
         ~none:(InvalidConfig "invalid or missing oauth configuration")
  in
  match grant_type with
  | Password ->
      Ok (Oauth.Password { client_id; username; password; client_secret })
  | Client_credentials ->
      let* client_secret =
        client_secret |> Option.to_result ~none:Client_secret_required
      in
      Ok (Oauth.Client_credentials { client_id; client_secret })

let oauth_discover (ctx : Oauth.t) http (tr : Conn.t) (cfg : Config.t) =
  let* credentials, ack =
    match read_auth tr with
    | Ok (AuthSASLContinue payload) ->
        Oauth.handle_server_first payload
        |> Result.map_error @@ fun e -> Auth_failed (Oauth.error_to_string e)
    | Ok _ -> Error (Auth_failed "expected SASLContinue message")
    | Error _ as e -> e
  in
  Conn.send (Wire.SASL (Message ack)) tr;
  let* client =
    Lazy.force http
    |> Result.map_error (fun _ -> Auth_failed "http client unavailable")
  in
  let* discovery_endpoint =
    credentials.openid_config
    |> Option.to_result
         ~none:(Auth_failed "server sent no openid-configuration")
  in
  let* auth = pick_oauth_grant_type cfg in
  let* token =
    Oauth.get_token client auth ~discovery_endpoint ~scopes:credentials.scope
    |> Result.map_error (fun m -> Auth_failed (Oauth.error_to_string m))
  in
  ctx.token <- Some token;
  Error Retry_requested (*postgres terminates the current socket*)

let oauth_verify (tr : Conn.t) =
  match read_auth tr with
  | Ok AuthOk -> Ok `Authenticated
  | Ok (AuthSASLContinue _) -> (
      Conn.send (Wire.SASL (Message Oauth.delimiter)) tr;
      match read_auth tr with
      | Error _ as e -> e
      | Ok _ -> Error (Auth_failed "invalid bearer token"))
  | Ok _ -> Error (Auth_failed "unexpected message after bearer token")
  | Error _ as e -> e

let oauth_exchange (ctx : Oauth.t) http (cfg : Config.t) (tr : Conn.t)
    mechanisms =
  let* mechanism =
    mechanisms
    |> List.find_opt (String.equal Oauth.plain)
    |> Option.to_result
         ~none:(Auth_failed "expected OAUTH BEARER authentication")
  in
  let payload = Oauth.start ?token:ctx.token () in
  tr |> Conn.send (Wire.SASL (Initial { mechanism; payload }));
  match ctx.token with
  | None -> oauth_discover ctx http tr cfg
  | Some _ -> oauth_verify tr

let make ~(http : Http_provider.t) () =
  let oauth = Oauth.create_ctx () in
  let http = lazy (http ()) in
  let handlers = Hashtbl.create 4 in
  let register mechs h =
    List.iter (fun x -> Hashtbl.replace handlers x h) mechs
  in
  register [ Scram.plus; Scram.plain ] scram_exchange;
  register [ Oauth.plain ] (oauth_exchange oauth http);
  { handlers }

let exchange t cfg tr mechanisms =
  match List.filter (Hashtbl.mem t.handlers) mechanisms with
  | [] ->
      Error
        (Auth_failed "server doesn't support any allowed authentication method")
  | m :: _ -> (Hashtbl.find t.handlers m) cfg tr mechanisms
