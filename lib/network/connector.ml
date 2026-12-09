type flow = [ `Flow | `R | `W | `Shutdown | `Close ] Eio.Resource.t

type error =
  | Resolve_failed of string
  | Connect_failed of string
  | Malformed_hostname
  | Tls of string

let error_to_string = function
  | Resolve_failed m -> "cannot resolve: " ^ m
  | Connect_failed m -> "cannot connect: " ^ m
  | Malformed_hostname -> "malformed host name"
  | Tls m -> "tls: " ^ m

type t = {
  tcp : sw:Eio.Switch.t -> host:string -> port:int -> (flow, error) result;
  tls :
    host:string ->
    ca_file:string option ->
    flow ->
    (flow * string option, error) result;
}

let ( let* ) = Result.bind

let dial ~net ~clock ~timeout ~sw host port =
  match Eio.Net.getaddrinfo_stream net host ~service:(string_of_int port) with
  | exception (Eio.Io _ as ex) ->
      Error (Resolve_failed (host ^ ": " ^ Printexc.to_string ex))
  | [] -> Error (Resolve_failed host)
  | addrs ->
      let rec go last_err = function
        | [] ->
            Error
              (Connect_failed (Printf.sprintf "%s:%d (%s)" host port last_err))
        | addr :: rest -> (
            let attempt () =
              match Eio.Net.connect ~sw net addr with
              | s -> Ok s
              | exception (Eio.Io _ as ex) ->
                  Error (`Io (Printexc.to_string ex))
            in
            match Eio.Time.with_timeout clock timeout attempt with
            | Ok s -> Ok (s :> flow)
            | Error `Timeout -> go "timed out" rest
            | Error (`Io m) -> go m rest)
      in
      go "no addresses" addrs

let parse_host host =
  match Ipaddr.of_string host with
  | Ok ip -> Ok (`Ip ip)
  | Error _ -> (
      match
        Stdlib.Result.bind (Domain_name.of_string host) Domain_name.host
      with
      | Ok host -> Ok (`Host host)
      | Error _ -> Error Malformed_hostname)

let upgrade ~host ~ca_file (flow : flow) =
  let* target = parse_host host in
  let* cfg =
    (match target with
      | `Host _ -> Tls_config.client ~ca_file ()
      | `Ip ip -> Tls_config.client ~ca_file ~ip ())
    |> Result.map_error (fun m -> Tls m)
  in
  match
    match target with
    | `Host h -> Tls_eio.client_of_flow cfg ~host:h flow
    | `Ip _ -> Tls_eio.client_of_flow cfg flow
  with
  | exception (Tls_eio.Tls_alert _ | Tls_eio.Tls_failure _) ->
      Error (Tls "handshake failed")
  | exception (Eio.Io _ | End_of_file) ->
      Error (Tls "connection lost during handshake")
  | tls ->
      let* epoch =
        Tls_eio.epoch tls |> Result.map_error (fun _ -> Tls "no tls epoch")
      in
      let binding =
        Tls.Engine.channel_binding epoch `Tls_server_endpoint
        |> Result.to_option
      in
      Ok ((tls :> flow), binding)

let make ~net ~clock ?(timeout = 5.0) () =
  {
    tcp = (fun ~sw ~host ~port -> dial ~net ~clock ~timeout ~sw host port);
    tls = (fun ~host ~ca_file flow -> upgrade ~host ~ca_file flow);
  }

let of_env env = make ~net:(Eio.Stdenv.net env) ~clock:(Eio.Stdenv.clock env) ()
