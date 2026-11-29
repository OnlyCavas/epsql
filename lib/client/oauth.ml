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

let ( let* ) = Result.bind

type error = Parse_failed of string

let error_to_string = function Parse_failed msg -> "invalid payload: " ^ msg

type t = { mutable token : string option }

let create_ctx () = { token = None }

(*NOTE fetch token and assign new one*)
let get_token () = Some "dmVyeWNyZWRpYmxldG9rZW4="
let plain = "OAUTHBEARER"
let g2_header = "n,,"
let delimiter = "\x01"

let start ?token () =
  let auth =
    token |> Option.map (fun t -> "Bearer " ^ t) |> Option.value ~default:""
    |> fun t -> Printf.sprintf "auth=%s%s%s" t delimiter delimiter
  in
  [ g2_header; auth ] |> String.concat delimiter

type credentials_request = {
  status : string;
  openid_config : string option;
  scope : string list;
}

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
