type t = { password : string; user : string; salt : string }

let make t =
  let md5 str = Digest.string str |> Digest.to_hex in
  "md5" ^ md5 (md5 (t.password ^ t.user) ^ t.salt)
