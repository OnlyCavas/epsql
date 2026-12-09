module Http_client = Epsql_http.Http_client

let ( let* ) = Result.bind

type error = Parse_failed of string | Fetch_failed of string

let error_to_string = function
  | Parse_failed msg -> "invalid payload: " ^ msg
  | Fetch_failed msg -> "oauth fetch token failed: " ^ msg

type t = { mutable token : string option }

let create_ctx () = { token = None }
let plain = "OAUTHBEARER"
let g2_header = "n,,"
let delimiter = "\x01"

let start ?token () =
  let auth =
    token |> Option.map (fun t -> "Bearer " ^ t) |> Option.value ~default:""
    |> fun t -> Printf.sprintf "auth=%s%s%s" t delimiter delimiter
  in
  [ g2_header; auth ] |> String.concat delimiter

module Json = struct
  type t = Yojson.Safe.t

  let parse (s : string) : (t, string) result =
    try Ok (Yojson.Safe.from_string s) with Yojson.Json_error msg -> Error msg

  let string_field key (j : t) : string option =
    match j with
    | `Assoc kv -> (
        match List.assoc_opt key kv with
        | Some (`String s) -> Some s
        | _ -> None)
    | _ -> None
end

let json_string field body =
  let* json = Json.parse body |> Result.map_error (fun m -> Parse_failed m) in
  Json.string_field field json
  |> Option.to_result ~none:(Parse_failed ("missing " ^ field))

type credentials_request = {
  status : string;
  openid_config : string option;
  scope : string list;
}

type password_auth = {
  client_id : string;
  username : string;
  password : string;
  client_secret : string option;
}

type client_credentials_auth = { client_id : string; client_secret : string }

type auth =
  | Password of password_auth
  | Client_credentials of client_credentials_auth

let parse_credentials payload =
  let* json =
    Json.parse payload |> Result.map_error @@ fun _ -> Parse_failed "oauth init"
  in
  let* status =
    json |> Json.string_field "status"
    |> Option.to_result ~none:(Parse_failed "missing status")
  in
  let scope =
    json |> Json.string_field "scope" |> Option.value ~default:""
    |> String.split_on_char ' '
    |> List.filter @@ fun entry -> entry <> ""
  in
  Ok
    {
      status;
      openid_config = Json.string_field "openid-configuration" json;
      scope;
    }

let handle_server_first payload =
  let* init = payload |> parse_credentials in
  Ok (init, delimiter)

let http_error = function
  | Http_client.Timeout -> Fetch_failed "request timed out"
  | Http_client.Bad_url u -> Fetch_failed ("bad url: " ^ u)
  | Http_client.Network m | Http_client.Tls m -> Fetch_failed m

let token_endpoint (client : Http_client.t) ~discovery_endpoint =
  let* (response : Http_client.response) =
    Http_client.get client
      ~headers:[ ("Accept", "application/json") ]
      discovery_endpoint
    |> Result.map_error http_error
  in
  if response.status <> 200 then
    Error (Fetch_failed ("discovery returned " ^ string_of_int response.status))
  else json_string "token_endpoint" response.body

let form auth ~scopes =
  let password_params (cfg : password_auth) =
    [
      ("grant_type", [ "password" ]);
      ("client_id", [ cfg.client_id ]);
      ("username", [ cfg.username ]);
      ("password", [ cfg.password ]);
    ]
    @
    match cfg.client_secret with
    | Some secret -> [ ("client_secret", [ secret ]) ]
    | None -> []
  in
  let client_credentials_params cfg =
    [
      ("grant_type", [ "client_credentials" ]);
      ("client_id", [ cfg.client_id ]);
      ("client_secret", [ cfg.client_secret ]);
    ]
  in
  (match auth with
    | Password cfg -> password_params cfg
    | Client_credentials cfg -> client_credentials_params cfg)
  @ match scopes with [] -> [] | s -> [ ("scope", [ String.concat " " s ]) ]

let fetch_token (client : Http_client.t) (auth : auth) ~token_endpoint ~scopes =
  let body = Uri.encoded_of_query (form auth ~scopes) in
  let headers =
    [
      ("Content-Type", "application/x-www-form-urlencoded");
      ("Accept", "application/json");
    ]
  in
  let* (response : Http_client.response) =
    client.request ~headers ~body `POST token_endpoint
    |> Result.map_error http_error
  in
  if response.status <> 200 then
    Error
      (Fetch_failed ("token endpoint returned " ^ string_of_int response.status))
  else json_string "access_token" response.body

let get_token (client : Http_client.t) (auth : auth) ~discovery_endpoint ~scopes
    =
  let* token_endpoint = token_endpoint client ~discovery_endpoint in
  fetch_token client auth ~token_endpoint ~scopes
