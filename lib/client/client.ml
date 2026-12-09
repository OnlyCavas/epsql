module Dsl = Epsql_dsl
module Conn = Epsql_wire.Conn
module Handshake = Epsql_wire.Handshake
module Connector = Epsql_network.Connector
module Wire = Epsql_wire.Message

let ( let* ) = Result.bind

type t = { conn : Conn.t }
type error = Auth.error

let error_to_string = Auth.error_to_string
let max_attempts = 5
let param_of_value value = Some (Dsl.Ast.show_value value)

let send (stmt : Dsl.Sql.stmt) t =
  (match stmt.params with
  | [] -> Conn.send_sql stmt.sql t.conn
  | params -> Conn.send_stmt stmt.sql (List.map param_of_value params) t.conn);
  t

let read t = Conn.read_response t.conn

let channel_binding_for_tls = function
  | Config.Prefer | Config.Require -> true
  | _ -> false

let connect_once ~sw ~(connector : Connector.t) ~(http : Http_provider.t) ~auth
    (cfg : Config.t) : (Conn.t, error) result =
  let* conn =
    Handshake.open_conn ~connector ~sw ~host:cfg.host ~port:cfg.port
      ~sslmode:cfg.sslmode ~ca_file:cfg.ca_file
    |> Stdlib.Result.map_error (fun e ->
        Auth.Connection_failed (Handshake.error_to_string e))
  in
  let fail e =
    Conn.close conn;
    Error e
  in
  match
    Conn.send (Wire.Startup { user = cfg.user; database = cfg.database }) conn;
    Auth.authenticate auth cfg conn
  with
  | Ok () -> (
      match Conn.wait_ready conn with
      | () -> Ok conn
      | exception Conn.Closed_by_server ->
          fail (Auth.Connection_failed "connection closed by server")
      | exception Conn.Protocol_error msg -> fail (Auth.Connection_failed msg))
  | Error e -> fail e
  | exception Conn.Closed_by_server ->
      fail (Auth.Connection_failed "connection closed by server")
  | exception Conn.Protocol_error msg -> fail (Auth.Connection_failed msg)
  | exception (Eio.Io _ | End_of_file) ->
      fail (Auth.Connection_failed "i/o error during startup")

let connect ~sw ~connector ~http (cfg : Config.t) : (t, error) result =
  let auth = Auth.make ~http () in
  let rec attempt tries =
    match connect_once ~sw ~connector ~http ~auth cfg with
    | Ok conn -> Ok { conn }
    | Error Auth.Retry_requested when tries > 1 -> attempt (tries - 1)
    | Error Auth.Retry_requested ->
        Error (Auth.Auth_failed "too many authentication retries")
    | Error e -> Error e
  in
  attempt max_attempts

let close t = Conn.close t.conn

let with_connect ~connector ~http cfg (f : t -> 'a) : ('a, error) result =
  Eio.Switch.run @@ fun sw ->
  let* client = connect ~sw ~connector ~http cfg in
  Fun.protect ~finally:(fun () -> close client) (fun () -> Ok (f client))
