let ( let* ) = Result.bind

type error =
  | Malformed_payload of string
  | Invalid_argument of string
  | Scram_error of string

let error_to_string = function
  | Invalid_argument msg -> "invalid argument: " ^ msg
  | Malformed_payload msg -> "payload malformed: " ^ msg
  | Scram_error msg -> "failed scram operation: " ^ msg

type policy = Never | Prefer | Require
type binding = No_binding | Tls_server_end_point of string

let plus = "SCRAM-SHA-256-PLUS"
let plain = "SCRAM-SHA-256"
let mechanism = function Tls_server_end_point _ -> plus | No_binding -> plain

let gs2_header = function
  | No_binding -> "n,,"
  | Tls_server_end_point _ -> "p=tls-server-end-point,,"

let select ~policy ?hash offered =
  let offers m = List.mem m offered in
  match (policy, hash) with
  | (Require | Prefer), Some hash when offers plus ->
      Ok (Tls_server_end_point hash)
  | (Prefer | Never), _ when offers plain -> Ok No_binding
  | _ -> Error (Scram_error "no supported SASL mechanism")

let cbind_input b =
  gs2_header b ^ match b with Tls_server_end_point data -> data | _ -> ""

type server_first = { raw : string; nonce : string; salt : string; iter : int }

let parse_field key payload =
  if payload.[0] = key && payload.[1] = '=' then
    Ok (String.sub payload 2 (String.length payload - 2))
  else Error (Malformed_payload payload)

let parse_server_first ~client_nonce data =
  match data |> String.split_on_char ',' with
  | nonce :: salt :: iter :: _ ->
      let* nonce = parse_field 'r' nonce in
      let* salt_b64 = parse_field 's' salt in
      let* iter = parse_field 'i' iter in
      let* () =
        if
          String.starts_with ~prefix:client_nonce nonce
          && String.length nonce > String.length client_nonce
        then Ok ()
        else Error (Invalid_argument "nonce")
      in
      let* salt =
        Base64.decode salt_b64
        |> Result.map_error (fun _ -> Invalid_argument "salt")
      in
      let* iter =
        match int_of_string_opt iter with
        | Some n when n > 0 && n <= 1_000_000 -> Ok n
        | _ -> Error (Invalid_argument "iterations")
      in
      Ok { raw = data; nonce; salt; iter }
  | _ -> Error (Malformed_payload "invalid server first message")

let parse_server_final data =
  let* server_sig = parse_field 'v' data in
  Base64.decode server_sig
  |> Result.map_error (fun _ -> Invalid_argument "invalid server signature")

let saslname str =
  let b = Buffer.create (String.length str) in
  String.iter
    (function
      | '=' -> Buffer.add_string b "=3D"
      | ',' -> Buffer.add_string b "=2D"
      | c -> Buffer.add_char b c)
    str;
  Buffer.contents b

let client_first_bare ~user ~client_nonce =
  Printf.sprintf "n=%s,r=%s" (saslname user) client_nonce

let client_final_without_proof ~binding nonce =
  let gs2_header = gs2_header binding in
  let header =
    match binding with
    | Tls_server_end_point hash -> gs2_header ^ hash
    | _ -> gs2_header
  in
  Printf.sprintf "c=%s,r=%s" (header |> Base64.encode_string) nonce

let client_final ~binding ~nonce ~proof =
  client_final_without_proof ~binding nonce ^ ",p=" ^ Base64.encode_string proof

let auth_message ~binding ~user ~client_nonce ~nonce ~server_first =
  [
    client_first_bare ~user ~client_nonce;
    server_first;
    client_final_without_proof ~binding nonce;
  ]
  |> String.concat ","

type scram_init = { password : string; bare : string; client_nonce : string }

let start ?(nonce = Crypto.generate_nonce ~size:18 ()) ~binding ~user ~password
    () =
  let bare = client_first_bare ~user ~client_nonce:nonce in
  ({ password; client_nonce = nonce; bare }, gs2_header binding ^ bare)

let handle_server_first { client_nonce; password } ~binding user payload =
  let* { nonce; raw; salt; iter } = parse_server_first ~client_nonce payload in
  let salted_password = Crypto.hi ~password ~salt ~iter in
  let client_key = Crypto.hmac ~key:salted_password "Client Key" in
  let auth =
    auth_message ~binding ~user ~client_nonce ~nonce ~server_first:raw
  in
  let client_signature =
    let stored_key = Crypto.h client_key in
    Crypto.hmac ~key:stored_key auth
  in
  let proof = Crypto.xor client_key client_signature in
  let expected_server_sig =
    let server_key = Crypto.hmac ~key:salted_password "Server Key" in
    Crypto.hmac ~key:server_key auth
  in
  Ok (client_final ~binding ~nonce ~proof, expected_server_sig)

let handle_server_final payload expected_sig =
  let* recv_sig = parse_server_final payload in
  if Eqaf.equal recv_sig expected_sig then Ok ()
  else Error (Scram_error "invalid server signature")
