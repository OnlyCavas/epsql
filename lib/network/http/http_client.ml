module Client = Cohttp_eio.Client

type error = Bad_url of string | Tls of string | Timeout | Network of string

type response = {
  status : int;
  headers : (string * string) list;
  body : string;
}

type t = {
  request :
    ?headers:(string * string) list ->
    ?body:string ->
    Http.Method.t ->
    string ->
    (response, error) result;
}

let max_body = 10 * 1024 * 1024

let https_wrapper tls_config =
 fun uri raw ->
  let host =
    Option.bind (Uri.host uri) (fun h ->
        Result.to_option
          (Result.bind (Domain_name.of_string h) Domain_name.host))
  in
  Tls_eio.client_of_flow ?host tls_config raw

let make ~net ~clock ?(timeout = 30.) ~tls_config () =
  let client = Client.make ~https:(Some (https_wrapper tls_config)) net in
  let request ?(headers = []) ?body meth url =
    match Uri.of_string url with
    | exception _ -> Error (Bad_url url)
    | uri -> (
        let run () =
          Eio.Switch.run @@ fun sw ->
          let headers = Http.Header.of_list headers in
          let body = Option.map Cohttp_eio.Body.of_string body in
          let resp, rbody = Client.call ~sw client ?body ~headers meth uri in
          let body =
            Eio.Buf_read.(parse_exn take_all) rbody ~max_size:max_body
          in
          {
            status = Http.Status.to_int (Http.Response.status resp);
            headers = Http.Header.to_list (Http.Response.headers resp);
            body;
          }
        in
        match Eio.Time.with_timeout_exn clock timeout run with
        | response -> Ok response
        | exception Eio.Time.Timeout -> Error Timeout
        | exception (Eio.Io _ as e) -> Error (Network (Printexc.to_string e))
        | exception Failure m -> Error (Network m)
        | exception End_of_file -> Error (Network "connection closed"))
  in
  { request }

let get t ?headers url = t.request ?headers `GET url

let of_env ?ca_file ?timeout env =
  match Epsql_network.Tls_config.client ~ca_file () with
  | Error m -> Error (Tls m)
  | Ok tls_config ->
      Ok
        (make ~net:(Eio.Stdenv.net env) ~clock:(Eio.Stdenv.clock env) ?timeout
           ~tls_config ())
