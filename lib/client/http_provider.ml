module Http_client = Epsql_http.Http_client

type t = unit -> (Http_client.t, Http_client.error) result
