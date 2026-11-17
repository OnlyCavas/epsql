type channel_binding = Prefer | Require | Disable

type t = {
  host : string;
  port : int;
  password : string option;
  user : string;
  database : string;
  channel_binding : channel_binding;
}

let string_of_channel_binding = function
  | "prefer" -> Prefer
  | "require" -> Require
  | "disable" -> Disable
  | _ -> Prefer
