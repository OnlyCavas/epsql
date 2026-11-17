open Epsql_ui
module Client = Epsql_client.Client
module Config = Epsql_client.Config
module Dsl = Epsql_dsl
module Sql = Epsql_dsl.Sql
module SqlDilect = Sql.MAKE (Sql.Postgres)
module Transport = Epsql_wire.Transport

module KeyDec = struct
  type t =
    | Char of char
    | Enter
    | Backspace
    | Delete
    | Left
    | Right
    | Up
    | Down
    | Home
    | End
    | Eof_Key
    | Tab
    | Clear_Screen
    | Ctrl_Backspace
    | Ctrl_Right
    | Ctrl_Left
    | Other

  let read_byte fd bytes =
    if Unix.read fd bytes 0 1 = 0 then raise End_of_file else Bytes.get bytes 0

  let read_key fd bytes =
    match read_byte fd bytes with
    | '\n' -> Enter
    | '\127' -> Backspace
    | '\b' -> Ctrl_Backspace
    | '\023' -> Ctrl_Backspace
    | '\004' -> Eof_Key
    | '\001' -> Home
    | '\005' -> End
    | '\012' -> Clear_Screen
    | '\t' -> Tab
    | '\027' -> (
        match read_byte fd bytes with
        | '[' | 'O' -> (
            match read_byte fd bytes with
            | 'A' -> Up
            | 'B' -> Down
            | 'C' -> Right
            | 'D' -> Left
            | 'H' -> Home
            | 'F' -> End
            | 'c' -> Ctrl_Right
            | 'd' -> Ctrl_Left
            | '1' -> (
                match read_byte fd bytes with
                | ';' -> (
                    let modifier = read_byte fd bytes in
                    match (modifier, read_byte fd bytes) with
                    | '5', 'C' -> Ctrl_Right
                    | '5', 'D' -> Ctrl_Left
                    | _ -> Other)
                | _ -> Other)
            | '3' ->
                ignore (read_byte fd bytes);
                Delete
            | _ -> Other)
        | 'b' -> Ctrl_Left
        | 'f' -> Ctrl_Right
        | _ -> Other)
    | c when c >= ' ' -> Char c
    | _ -> Other
end

module History = struct
  type t = { entries : string list; max : int }

  let empty = { entries = []; max = 500 }
  let nth history idx = List.nth_opt history.entries idx

  let add history line =
    if String.trim line = "" then history
    else
      match history.entries with
      | last :: _ when line = last -> history
      | es ->
          {
            history with
            entries = List.filteri (fun i _ -> i < history.max) (line :: es);
          }

  type navigation = { idx : int; draft : string }

  let start = { idx = -1; draft = "" }

  let prev history nav ~current =
    let idx = nav.idx + 1 in
    match nth history idx with
    | None -> None
    | Some str ->
        let draft = if nav.idx = -1 then current else nav.draft in
        Some (str, { idx; draft })

  let next history nav =
    match nav.idx with
    | -1 -> None
    | 0 -> Some (nav.draft, { nav with idx = -1 })
    | i ->
        Option.map
          (fun s -> (s, { nav with idx = nav.idx - 1 }))
          (nth history (i - 1))
end

let clear_console () = print_string "\027[H\027[2J\027[3J"
let prompt = "λ "
let prompt_with = 2

let is_word_char c =
  (c >= 'a' && c <= 'z')
  || (c >= 'A' && c <= 'Z')
  || (c >= '0' && c <= '9')
  || c = '_'

let word_left l p =
  let i = ref p in
  while !i > 0 && not (is_word_char l.[!i - 1]) do
    decr i
  done;
  while !i > 0 && is_word_char l.[!i - 1] do
    decr i
  done;
  !i

let word_right l p =
  let n = String.length l in
  let i = ref p in
  while !i < n && not (is_word_char l.[!i]) do
    incr i
  done;
  while !i < n && is_word_char l.[!i] do
    incr i
  done;
  !i

let read_statement history =
  let fd = Unix.stdin in
  let old = Unix.tcgetattr fd in
  Unix.tcsetattr fd Unix.TCSADRAIN
    { old with c_icanon = false; c_echo = false; c_vmin = 1; c_vtime = 0 };
  Fun.protect ~finally:(fun () -> Unix.tcsetattr fd Unix.TCSADRAIN old)
  @@ fun () ->
  let b = Bytes.create 1 in
  let line = ref "" and pos = ref 0 in
  let nav = ref History.start in
  let redraw () =
    print_string ("\r\027[K" ^ prompt ^ Highlight.colorize !line);
    let col = prompt_with + !pos in
    if col > 0 then Printf.printf "\r\027[%dC" col;
    flush stdout
  in
  let set_line str =
    line := str;
    pos := String.length str
  in
  let insert c =
    let l = !line and p = !pos in
    line :=
      String.sub l 0 p ^ String.make 1 c ^ String.sub l p (String.length l - p);
    incr pos
  in
  let delete_at p =
    let l = !line in
    line := String.sub l 0 p ^ String.sub l (p + 1) (String.length l - p - 1);
    decr pos
  in
  let rec loop () =
    redraw ();
    match KeyDec.read_key fd b with
    | Tab ->
        let l = !line in
        let start =
          match String.rindex_from_opt l (max 0 (!pos - 1)) ' ' with
          | Some i when !pos > 0 -> i + 1
          | _ -> 0
        in
        let prefix = String.sub l start (!pos - start) in
        (match Suggestions.complete prefix Dsl.Parser.Keyword.to_list with
        | Some word when String.length word > String.length prefix ->
            let rest = String.sub l !pos (String.length l - !pos) in
            line := String.sub l 0 start ^ word ^ rest;
            pos := start + String.length word
        | _ -> ());
        loop ()
    | Enter ->
        print_newline ();
        !line
    | Eof_Key when !line = "" ->
        print_newline ();
        raise End_of_file
    | Eof_Key -> loop ()
    | Char c ->
        insert c;
        loop ()
    | Backspace ->
        if !pos > 0 then delete_at (!pos - 1);
        loop ()
    | Delete ->
        if !pos < String.length !line then delete_at !pos;
        loop ()
    | Ctrl_Backspace ->
        let p = word_left !line !pos in
        line :=
          String.sub !line 0 p
          ^ String.sub !line !pos (String.length !line - !pos);
        pos := p;
        loop ()
    | Ctrl_Left ->
        pos := word_left !line !pos;
        loop ()
    | Left ->
        if !pos > 0 then decr pos;
        loop ()
    | Ctrl_Right ->
        pos := word_right !line !pos;
        loop ()
    | Right ->
        if !pos < String.length !line then incr pos;
        loop ()
    | Home ->
        pos := 0;
        loop ()
    | End ->
        pos := String.length !line;
        loop ()
    | Up ->
        (match History.prev history !nav ~current:!line with
        | Some (draft, n) ->
            set_line draft;
            nav := n
        | None -> ());
        loop ()
    | Down ->
        (match History.next history !nav with
        | Some (draft, n) ->
            set_line draft;
            nav := n
        | None -> ());
        loop ()
    | Clear_Screen ->
        clear_console ();
        loop ()
    | _ -> loop ()
  in
  loop ()

type session = {
  history : History.t;
  debug : bool;
  config : Config.t;
  prev : Config.t option;
}

type state = { session : session; connection : Client.t }
type status = Exit | Switch of session

let execute (stmt : Sql.stmt) { connection; session = { debug } } =
  if debug then stmt.sql |> print_endline;
  Client.send stmt connection

let rec run ({ session; connection } as state) =
  match read_statement session.history with
  | exception End_of_file ->
      Client.close connection;
      print_newline ();
      Exit
  | input -> (
      let session =
        { session with history = History.add session.history input }
      in
      let state = { state with session } in
      match Dsl.Special.classify input with
      | Special Quit ->
          Client.close connection;
          Exit
      | Special Debug ->
          let session = { session with debug = not session.debug } in
          Printf.printf "debug %s\n" (if session.debug then "on" else "off");
          run { state with session }
      | Special (Use "") ->
          print_endline "usage: @use dbname";
          run state
      | Special (Use database) ->
          Switch { session with config = { session.config with database } }
      | Special Clear ->
          clear_console ();
          run state
      | Special Help ->
          Dsl.Special.help () |> print_endline;
          run state
      | Unknown name ->
          Printf.printf "unknown command %c%s (try %ch)\n" Dsl.Special.prefix
            name Dsl.Special.prefix;
          run state
      | Query q ->
          if session.debug then Dsl.Parser.print_tokens q;
          (match Dsl.Parser.parse input with
          | Ok cmd ->
              let stmt = SqlDilect.to_stmt cmd in
              execute stmt state |> Client.read |> Render.render
          | Error msg ->
              msg |> print_endline;
              Printf.printf "invalid query %s (try %ch)\n" input
                Dsl.Special.prefix);
          run state)

let rec session_loop ~connect session =
  let result =
    connect session.config (fun connection -> run { connection; session })
  in
  match result with
  | Ok Exit -> Ok ()
  | Ok (Switch session) -> session_loop ~connect session
  | Error err -> (
      let err = Client.error_to_string err in
      match session.prev with
      (*FIX it exits whenever it's the first switch*)
      | None -> Error err
      | Some prev ->
          session_loop ~connect { session with config = prev; prev = None })

let run ~connect cfg =
  session_loop ~connect
    { history = History.empty; debug = false; config = cfg; prev = None }
