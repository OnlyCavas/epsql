module Config = Epsql_client.Config

type block = { patterns : string list; opts : (string * string) list }

let ( let* ) = Result.bind

let show_block b =
  let list f xs = "[" ^ String.concat "; " (List.map f xs) ^ "]" in
  Printf.sprintf "{ patterns = %s; opts = %s }"
    (list (Printf.sprintf "%S") b.patterns)
    (list (fun (k, v) -> Printf.sprintf "(%S, %S)" k v) b.opts)

let show_t (t : Config.t) =
  Printf.sprintf
    "{ host = %S; port = %d; user = %S; database = %S; password = %s }" t.host
    t.port t.user t.database
    (if t.password = None then "<none>" else "<hidden>")

let parse text =
  let finish cur blocks =
    match cur with
    | Some b -> { b with opts = b.opts |> List.rev } :: blocks
    | None -> blocks
  in
  let step (blocks, cur) line =
    let line = String.trim line in
    if line = "" || line.[0] = '#' then (blocks, cur)
    else
      match String.index_opt line ' ' with
      | None -> failwith ("bad config at " ^ line)
      | Some i -> (
          let key = String.lowercase_ascii (String.sub line 0 i) in
          let value =
            String.trim (String.sub line i (String.length line - i))
          in
          if key = "host" then
            ( finish cur blocks,
              Some { patterns = String.split_on_char ' ' value; opts = [] } )
          else
            match cur with
            | Some b -> (blocks, Some { b with opts = (key, value) :: b.opts })
            | None -> failwith "option before any Host line")
  in
  let blocks, cur =
    String.split_on_char '\n' text |> List.fold_left step ([], None)
  in
  finish cur blocks |> List.rev

let find_block needle (blocks : block list) =
  blocks
  |> List.find_opt (fun b ->
      List.exists (fun p -> p = "*" || p = needle) b.patterns)

let get_opt key (block : block) =
  block.opts |> List.assoc_opt @@ String.lowercase_ascii key

let lookup needle (blocks : block list) =
  blocks
  |> List.fold_left
       (fun acc b ->
         if List.exists (fun p -> p = "*" || p = needle) b.patterns then
           b.opts
           |> List.fold_left
                (fun acc (k, v) ->
                  if List.mem_assoc k acc then acc else (k, v) :: acc)
                acc
         else acc)
       []

let validate_oauth (oauth : Config.oauth) =
  if oauth.issuer = "" then Error "OAuthIssuer is required"
  else if oauth.client_id = "" then Error "OAuthClientId is required"
  else
    match oauth.grant_type with
    | Password ->
        if oauth.username = "" then
          Error "OAuthUsername is required for password grant"
        else if oauth.password = "" then
          Error "OAuthPassword is required for password grant"
        else Ok oauth
    | Client_credentials -> (
        match oauth.client_secret with
        | None | Some "" ->
            Error "OAuthClientSecret is required for client_credentials grant"
        | Some _ -> Ok oauth)

let resolve (opts : (string * string) list) : (Config.t, string) result =
  let d = Config.default in
  let get key fallback =
    Option.value (List.assoc_opt key opts) ~default:fallback
  in
  let parse key of_string default =
    match List.assoc_opt key opts with
    | None -> Ok default
    | Some s -> of_string s
  in
  let* port =
    match int_of_string_opt (get "port" (string_of_int d.port)) with
    | Some p -> Ok p
    | None -> Error "invalid Port"
  in
  let* sslmode = parse "sslmode" Config.sslmode_of_string d.sslmode in
  let* channel_binding =
    parse "channelbinding" Config.channel_binding_of_string d.channel_binding
  in
  let* oauth =
    let has_oauth =
      List.exists (fun (key, _) -> String.starts_with ~prefix:"oauth" key) opts
    in
    if not has_oauth then begin
      Ok None
    end
    else
      let* grant_type =
        parse "oauthgranttype" Config.grant_type_of_string Config.Password
      in
      let* oauth =
        validate_oauth
          {
            Config.issuer = get "oauthissuer" "";
            grant_type;
            client_id = get "oauthclientid" "";
            client_secret = List.assoc_opt "oauthclientsecret" opts;
            username = get "oauthusername" "";
            password = get "oauthpassword" "";
          }
      in
      Ok (Some oauth)
  in
  Ok
    {
      Config.host = get "hostname" d.host;
      port;
      user = get "user" d.user;
      database = get "database" d.database;
      password = List.assoc_opt "password" opts;
      ca_file = List.assoc_opt "sslrootcert" opts;
      sslmode;
      channel_binding;
      oauth;
    }

let config_for name blocks = resolve (lookup name blocks)

let load ~path name =
  match In_channel.with_open_text path In_channel.input_all with
  | exception Sys_error m -> Error m
  | text -> (
      match parse text with
      | exception Failure m -> Error m
      | blocks -> config_for name blocks)
