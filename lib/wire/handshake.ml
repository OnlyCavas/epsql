module Connector = Epsql_network.Connector

let ( let* ) = Stdlib.Result.bind

type sslmode = Disable | Prefer | Require

type error =
  | Net of Connector.error
  | Tls_unsupported
  | Bad_ssl_reply of string

let error_to_string = function
  | Net e -> Connector.error_to_string e
  | Tls_unsupported -> "server does not support TLS"
  | Bad_ssl_reply s -> "unexpected SSLRequest reply: " ^ String.escaped s

let ssl_request = "\000\000\000\008\004\210\022\047"

let open_conn ~(connector : Connector.t) ~sw ~host ~port ~sslmode ~ca_file =
  let net r = Stdlib.Result.map_error (fun e -> Net e) r in
  let* tcp = connector.tcp ~sw ~host ~port |> net in
  match sslmode with
  | Disable -> Ok (Conn.make tcp)
  | Prefer | Require -> (
      Eio.Flow.copy_string ssl_request tcp;
      let b = Cstruct.create 1 in
      Eio.Flow.read_exact tcp b;
      match Cstruct.to_string b with
      | "S" ->
          let* flow, channel_binding =
            connector.tls ~host ~ca_file tcp |> net
          in
          Ok (Conn.make ?channel_binding flow)
      | "N" when sslmode = Prefer -> Ok (Conn.make tcp)
      | "N" -> Error Tls_unsupported
      | other -> Error (Bad_ssl_reply other))
