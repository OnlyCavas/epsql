module Wire = Message

type flow = Epsql_network.Connector.flow

type t = {
  flow : flow;
  reader : Eio.Buf_read.t;
  channel_binding : string option;
}

exception Closed_by_server
exception Protocol_error of string

let make ?channel_binding (flow : flow) =
  {
    flow;
    reader = Eio.Buf_read.of_flow flow ~max_size:max_int;
    channel_binding;
  }

let channel_binding t = t.channel_binding

let read_message t =
  try
    let open Eio.Buf_read in
    let tp = any_char t.reader in
    let len = t.reader |> BE.uint32 |> Int32.to_int in
    let payload = take (len - 4) t.reader in
    (tp, Bytes.of_string payload)
  with End_of_file -> raise Closed_by_server

let rec wait_ready t =
  match Wire.decode (read_message t) with
  | ReadyForQuery _ -> ()
  | ErrorResponse e -> raise (Protocol_error ("startup: " ^ e.message))
  | _ -> wait_ready t

let read_response t : Result.response =
  let rec go (cur : Result.t option) acc errs =
    match Wire.decode (read_message t) with
    | RowDescription fields ->
        let columns : Result.column list =
          List.map
            (fun (f : Wire.field) ->
              { Result.name = f.name; type_oid = f.type_iod })
            fields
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
          | Some r -> { r with rows = List.rev r.rows; tag }
          | None -> { Result.columns = []; rows = []; tag }
        in
        go None (result :: acc) errs
    | ErrorResponse err -> go cur acc (err :: errs)
    | ReadyForQuery _ ->
        { Result.result = List.rev acc; errors = List.rev errs }
    | _ -> go cur acc errs
  in
  go None [] []

let send_string t str = Eio.Flow.copy_string str t.flow
let send (msg : Wire.front_message) t = send_string t (Wire.encode msg)

let send_all msgs t =
  msgs |> List.map Wire.encode |> String.concat "" |> send_string t

let send_sql sql t = send (Query sql) t

let send_stmt sql params t =
  send_all
    [
      Parsed { stmt = ""; query = sql; paramter_types = [] };
      Bind { portal = ""; stmt = ""; params };
      Describe (`Portal, "");
      Execute { portal = ""; max_col = 0 };
      Sync;
    ]
    t

let close t =
  (try send Terminate t with Eio.Io _ | End_of_file -> ());
  (try Eio.Flow.shutdown t.flow `Send with Eio.Io _ -> ());
  try Eio.Resource.close t.flow with Eio.Io _ -> ()
