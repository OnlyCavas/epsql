let ( let* ) = Result.bind

let authenticator ~ca_file : (X509.Authenticator.t, string) result =
  match ca_file with
  | Some path -> (
      match In_channel.with_open_bin path In_channel.input_all with
      | exception Sys_error m -> Error m
      | pem -> (
          match X509.Certificate.decode_pem pem with
          | Error (`Msg m) -> Error ("invalid CA file: " ^ m)
          | Ok cert ->
              Ok
                (X509.Authenticator.chain_of_trust
                   ~time:(fun () -> Some (Ptime_clock.now ()))
                   [ cert ])))
  | None -> Ca_certs.authenticator () |> Result.map_error (fun (`Msg m) -> m)

let client ~ca_file ?ip () : (Tls.Config.client, string) result =
  let* base = authenticator ~ca_file in
  let authenticator : X509.Authenticator.t =
    match ip with
    | Some ip -> fun ?ip:_ ~host:_ certs -> base ~ip ~host:None certs
    | None -> base
  in
  Tls.Config.client ~authenticator () |> Result.map_error (fun (`Msg m) -> m)
