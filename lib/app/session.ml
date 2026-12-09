module Connector = Epsql_network.Connector
module Http_client = Epsql_http.Http_client
module Client = Epsql_client.Client
module Config_ = Epsql_client.Config

type t = {
  with_connection :
    'a. Config_.t -> (Client.t -> 'a) -> ('a, Client.error) result;
}

let make eio_env =
  let connector = Connector.of_env eio_env in
  let http ~ca_file () = Http_client.of_env ?ca_file eio_env in
  {
    with_connection =
      (fun (cfg : Config_.t) f ->
        Client.with_connect ~connector ~http:(http ~ca_file:cfg.ca_file) cfg f);
  }
