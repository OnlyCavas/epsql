type channel_binding = Prefer | Require | Disable
type sslmode = Epsql_wire.Handshake.sslmode = Disable | Prefer | Require
type oauth_grant_type = Password | Client_credentials

type oauth = {
  issuer : string;
  grant_type : oauth_grant_type;
  client_id : string;
  client_secret : string option;
  username : string;
  password : string;
}

type t = {
  host : string;
  port : int;
  user : string;
  database : string;
  password : string option;
  sslmode : sslmode;
  ca_file : string option;
  channel_binding : channel_binding;
  oauth : oauth option;
}

let default =
  {
    host = "localhost";
    port = 5432;
    user = "postgres";
    database = "postgres";
    password = None;
    sslmode = Prefer;
    ca_file = None;
    channel_binding = Prefer;
    oauth = None;
  }

let channel_binding_of_string : string -> (channel_binding, string) result =
  function
  | "prefer" -> Ok Prefer
  | "require" -> Ok Require
  | "disable" -> Ok Disable
  | s -> Error ("invalid channel_binding: " ^ s)

let grant_type_of_string : string -> (oauth_grant_type, string) result =
  function
  | "password" -> Ok Password
  | "client_credentials" -> Ok Client_credentials
  | s -> Error ("invalid oauth grant type: " ^ s)

let sslmode_of_string : string -> (sslmode, string) result = function
  | "prefer" -> Ok Prefer
  | "require" -> Ok Require
  | "disable" -> Ok Disable
  | s -> Error ("invalid sslmode: " ^ s)
