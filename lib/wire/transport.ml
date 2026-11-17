module Wire = Message

let ( let* ) = Stdlib.Result.bind

type error =
  | Connection_failed of string
  | Malformed_hostname
  | Tls_error of string

let error_to_string = function
  | Connection_failed msg -> "connection failed: " ^ msg
  | Malformed_hostname -> "malformed host name"
  | Tls_error msg -> "tls: " ^ msg

type t = {
  flow : Eio.Flow.two_way_ty Eio.Resource.t;
  reader : Eio.Buf_read.t;
  channel_binding : string option;
  close_fd : unit -> unit;
}

type env = {
  net : [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
}

let env_of_eio e = { net = Eio.Stdenv.net e; clock = Eio.Stdenv.clock e }

let read_message t =
  try
    let open Eio.Buf_read in
    let tp = any_char t.reader in
    let len = t.reader |> BE.uint32 |> Int32.to_int in
    let payload = take (len - 4) t.reader in
    (tp, Bytes.of_string payload)
  with End_of_file -> failwith "connection closed by server"

let rec wait_ready t =
  match Wire.decode (read_message t) with
  | ReadyForQuery _ -> ()
  | ErrorResponse e -> failwith ("startup: " ^ e.message)
  | _ -> wait_ready t

let send_string t str = Eio.Flow.copy_string str t.flow
let send (msg : Wire.front_message) t = Wire.encode msg |> send_string t

let send_all msgs t =
  msgs |> List.map Wire.encode |> String.concat "" |> send_string t

let send_sql sql t = t |> send (Query sql)

let send_stmt sql params t =
  t
  |> send_all
       [
         Parsed { stmt = ""; query = sql; paramter_types = [] };
         Bind { portal = ""; stmt = ""; params };
         Describe (`Portal, "");
         Execute { portal = ""; max_col = 0 };
         Sync;
       ]

let rec read_response t : Result.response =
  let rec go (cur : Result.t option) acc errs =
    match Wire.decode (t |> read_message) with
    | RowDescription fields ->
        let columns : Result.column list =
          fields
          |> List.map (fun (f : Wire.field) ->
              { Result.name = f.name; type_oid = f.type_iod })
        in
        go (Some { columns; rows = []; tag = "" }) acc errs
    | DataRow cols ->
        go
          (Option.map
             (fun (r : Result.t) -> { r with rows = cols :: r.rows })
             cur)
          acc errs
    | CommandComplete tag ->
        let result =
          match cur with
          | Some r -> { r with rows = r.rows |> List.rev; tag }
          | None -> { columns = []; rows = []; tag }
        in
        go None (result :: acc) []
    | ErrorResponse err -> go cur acc (err :: errs)
    | ReadyForQuery _ ->
        { Result.result = acc |> List.rev; errors = errs |> List.rev }
    | _ -> go cur acc errs
  in
  go None [] []

let dial ~sw ~env host port =
  match
    Eio.Net.getaddrinfo_stream env.net host ~service:(string_of_int port)
  with
  | exception (Eio.Io _ as ex) ->
      Error
        (Connection_failed
           ("cannot resolve " ^ host ^ ": " ^ Printexc.to_string ex))
  | [] -> Error (Connection_failed ("cannot resolve " ^ host))
  | addrs ->
      let rec go last_err = function
        | [] ->
            Error
              (Connection_failed
                 (Printf.sprintf "cannot connect to %s:%d (%s)" host port
                    last_err))
        | addr :: rest -> (
            let attempt () =
              match Eio.Net.connect ~sw env.net addr with
              | tcp -> Ok tcp
              | exception (Eio.Io _ as ex) ->
                  Error (`Io (Printexc.to_string ex))
            in
            match Eio.Time.with_timeout env.clock 5.0 attempt with
            | Ok tcp -> Ok tcp
            | Error `Timeout -> go "timed out" rest
            | Error (`Io msg) -> go msg rest)
      in
      go "no addresses" addrs

type connect_opts = { host : string; port : int; tls : bool }

let make ~close_fd ?channel_binding flow =
  {
    flow;
    reader = Eio.Buf_read.of_flow flow ~max_size:max_int;
    close_fd;
    channel_binding;
  }

let parse_host host =
  match Ipaddr.of_string host with
  | Ok ip -> Ok (`Ip ip)
  | Error _ -> (
      match
        Stdlib.Result.bind (Domain_name.of_string host) Domain_name.host
      with
      | Ok host -> Ok (`Host host)
      | Error _ -> Error Malformed_hostname)

let authenticator_from_pem path =
  let pem_cert = In_channel.with_open_bin path In_channel.input_all in
  match pem_cert |> X509.Certificate.decode_pem with
  | Error (`Msg m) -> failwith "invalid pem certification file"
  | Ok cert ->
      X509.Authenticator.chain_of_trust
        ~time:(fun () -> Some (Ptime_clock.now ()))
        [ cert ]

let tls_config ?ip () =
  let base =
    match Sys.getenv_opt "CA_CERT" with
    | Some cert_path -> authenticator_from_pem cert_path
    | None -> (
        match Ca_certs.authenticator () with
        | Ok auth -> auth
        | Error (`Msg msg) -> failwith msg)
  in
  let with_ip (ip : Ipaddr.t) (auth : X509.Authenticator.t) :
      X509.Authenticator.t =
   fun ?ip:_ ~host:_ certs -> auth ~ip ~host:None certs
  in
  let authenticator =
    match ip with Some ip -> with_ip ip base | None -> base
  in
  match Tls.Config.client ~authenticator () with
  | Ok a -> a
  | Error (`Msg m) -> failwith m

let create ~sw ~env (opts : connect_opts) =
  let ssl_init_request = "\000\000\000\008\004\210\022\047" in
  let* tcp = dial ~sw ~env opts.host opts.port in
  let close_fd () = Eio.Resource.close tcp in
  if not opts.tls then
    Ok (make ~close_fd (tcp :> Eio.Flow.two_way_ty Eio.Resource.t))
  else begin
    Eio.Flow.copy_string ssl_init_request tcp;
    let b = Cstruct.create 1 in
    Eio.Flow.read_exact tcp b;
    match Cstruct.to_string b with
    | "S" ->
        let* tls_flow =
          match opts.host |> parse_host with
          | Ok (`Host host) ->
              Ok (Tls_eio.client_of_flow (tls_config ()) ~host tcp)
          | Ok (`Ip ip) -> Ok (Tls_eio.client_of_flow (tls_config ~ip ()) tcp)
          | Error e -> Error e
        in
        let* epoch =
          Tls_eio.epoch tls_flow
          |> Stdlib.Result.map_error (fun _ ->
              Tls_error "failed to establish tls channel binding")
        in
        let* channel_binding =
          Tls.Engine.channel_binding epoch `Tls_server_endpoint
          |> Stdlib.Result.map_error (fun _ -> Tls_error "")
        in
        Ok
          (make ~close_fd ~channel_binding
             (tls_flow :> Eio.Flow.two_way_ty Eio.Resource.t))
    | "N" -> Error (Tls_error "server does not support TLS")
    | other ->
        Error
          (Connection_failed
             ("unexpected SSLRequest reply: " ^ String.escaped other))
  end

let close t =
  (try send Terminate t with Eio.Io _ | End_of_file -> ());
  (try Eio.Flow.shutdown t.flow `Send with Eio.Io _ -> ());
  try t.close_fd () with Eio.Io _ -> ()
