let setup () = Mirage_crypto_rng_unix.use_default ()

let generate_nonce ?(size = 16) () =
  let random = Mirage_crypto_rng.generate size in
  Base64.encode_string random

let xor a b =
  if String.length a <> String.length b then invalid_arg "xor: length mismatch";
  String.init (a |> String.length) (fun c ->
      Char.chr (Char.code a.[c] lxor Char.code b.[c]))

let h payload = Digestif.SHA256.(digest_string payload |> to_raw_string)

let hmac ~key message =
  Digestif.SHA256.(hmac_string ~key message |> to_raw_string)

let hi ~password ~salt ~iter =
  let prev = hmac ~key:password (salt ^ "\000\000\000\001") in
  let rec go cur prev i =
    if i >= iter then cur
    else
      let next = hmac ~key:password prev in
      go (xor cur next) next (i + 1)
  in
  go prev prev 1
