module Psql = Epsql_client.Client
module App = Epsql_app
module Config = App.Config
module Repl = App.Repl
module Session = App.Session
module Dsl = Epsql_dsl
module Ui = Epsql_ui
module SqlDialect = Dsl.Sql.MAKE (Dsl.Sql.Postgres)

let ( let* ) = Result.bind

let config_path () =
  match Sys.getenv_opt "EPSQL_CONFIG" with
  | Some p -> p
  | None ->
      let home = Option.value (Sys.getenv_opt "HOME") ~default:"." in
      Filename.concat home ".epsql/config"

let load_config profile =
  let path = config_path () in
  if Sys.file_exists path then Config.load ~path profile
  else Config.resolve (Config.lookup profile [])

let split_profile = function
  | word :: args when String.length word > 1 && word.[0] = '@' ->
      (String.sub word 1 (String.length word - 1), args)
  | args -> ("", args)

let run_once (session : Session.t) cfg input =
  let* cmd = Dsl.Parser.parse input in
  if Unix.isatty Unix.stdout then
    print_endline ("λ " ^ Ui.Highlight.colorize input);
  session.with_connection cfg (fun conn ->
      conn
      |> Psql.send (SqlDialect.to_stmt cmd)
      |> Psql.read |> Ui.Render.render)
  |> Result.map_error Psql.error_to_string

let run eio_env =
  let profile, args = Sys.argv |> Array.to_list |> List.tl |> split_profile in
  let* cfg = load_config profile in
  let session = Session.make eio_env in
  match args with
  | [] -> Repl.run session cfg
  | words -> run_once session cfg (String.concat " " words)

let () =
  let code =
    Eio_main.run @@ fun env ->
    Epsql_client.Crypto.setup ();
    match run env with
    | Ok () -> 0
    | Error msg ->
        prerr_endline ("epsql: " ^ msg);
        1
    | exception (Eio.Io _ as e) ->
        prerr_endline ("epsql: " ^ Printexc.to_string e);
        1
  in
  exit code
