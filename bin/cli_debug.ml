module Json = Pia.Json


(* Debug Adapter Protocol server over stdio (see docs/APLICACOES_REAIS.md).
   The adapter launches the program under `pia run --debug`; the
   debuggee's generated code calls pia_debug_stmt per statement,
   which connects to a Unix socket owned by this adapter and
   exchanges a tiny line protocol:
     debuggee -> adapter: "STOP <file> <line> <function>"
     adapter -> debuggee: "BP <line> <0|1> <path>", "GO"/"CONT"/"STEP"/"QUIT"
   Only the main task is hooked (spawned tasks run free), so there
   is a single debug thread (id 1, "main") and stack traces have
   one frame: the statement that stopped. Program stdout is
   forwarded as DAP output events. *)

type json = Json.t

exception Exit_adapter of int

let write_mutex = Mutex.create ()
let seq_counter = ref 0

let send_json value =
  Mutex.lock write_mutex;
  let body = Json.render value in
  Printf.printf "Content-Length: %d\r\n\r\n%s" (String.length body) body;
  flush stdout;
  Mutex.unlock write_mutex

let next_seq () =
  Mutex.lock write_mutex;
  incr seq_counter;
  let value = !seq_counter in
  Mutex.unlock write_mutex;
  value

let respond request_seq success body =
  let fields =
    [
      ("seq", Json.Int (next_seq ()));
      ("type", Json.Str "response");
      ("request_seq", Json.Int request_seq);
      ("command", Json.Str "");
      ("success", Json.Bool success);
    ]
  in
  let fields =
    match body with Some body -> fields @ [ ("body", body) ] | None -> fields
  in
  send_json (Json.Obj fields)

let respond_to request_seq command success body =
  let fields =
    [
      ("seq", Json.Int (next_seq ()));
      ("type", Json.Str "response");
      ("request_seq", Json.Int request_seq);
      ("command", Json.Str command);
      ("success", Json.Bool success);
    ]
  in
  let fields =
    match body with Some body -> fields @ [ ("body", body) ] | None -> fields
  in
  send_json (Json.Obj fields)

let send_event name body =
  send_json
    (Json.Obj
       [
         ("seq", Json.Int (next_seq ()));
         ("type", Json.Str "event");
         ("event", Json.Str name);
         ("body", body);
       ])

let read_message () =
  let content_length = ref None in
  let rec read_headers () =
    match input_line stdin with
    | exception End_of_file -> None
    | line ->
        let line = String.trim line in
        if line = "" then Some ()
        else if String.starts_with ~prefix:"Content-Length:" line then (
          (match
             int_of_string_opt
               (String.trim
                  (String.sub line (String.length "Content-Length:")
                     (String.length line - String.length "Content-Length:")))
           with
           | Some parsed -> content_length := Some parsed
           | None -> ());
          read_headers ())
        else read_headers ()
  in
  match read_headers () with
  | None -> None
  | Some () -> (
      match !content_length with
      | None -> None
      | Some length -> (
          try Some (really_input_string stdin length)
          with End_of_file -> None))

let obj_get = Json.get
let as_string = Json.as_string
let as_int = Json.as_int

let run_debug_adapter () =
  (* Writes to a closing debuggee socket must surface as errors,
     not kill the adapter with SIGPIPE. *)
  ignore (Sys.signal Sys.sigpipe Sys.Signal_ignore);
  let sock_path =
    Filename.concat
      (Option.value ~default:"/tmp" (Sys.getenv_opt "TMPDIR"))
      ("pia-debug-" ^ string_of_int (Unix.getpid ()) ^ ".sock")
  in
  let listen_fd = Unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  Unix.bind listen_fd (Unix.ADDR_UNIX sock_path);
  Unix.listen listen_fd 1;
  let debuggee_pid = ref None in
  let debuggee_fd = ref None in
  let write_mutex_sock = Mutex.create () in
  let send_debuggee line =
    match !debuggee_fd with
    | None -> ()
    | Some fd ->
        Mutex.lock write_mutex_sock;
        (try
           let data = line ^ "\n" in
           ignore
             (Unix.send fd (Bytes.of_string data) 0 (String.length data) []);
         with Unix.Unix_error _ -> ());
        Mutex.unlock write_mutex_sock
  in
  let last_stop : (string * int * string) option ref = ref None in
  let terminated_sent = ref false in
  let send_terminated () =
    if not !terminated_sent then begin
      terminated_sent := true;
      send_event "terminated" (Json.Obj [ ("restart", Json.Bool false) ])
    end
  in
  let breakpoints : (string, int list) Hashtbl.t = Hashtbl.create 16 in
  let initial_sync_pending = ref true in
  let forward_all_breakpoints () =
    Hashtbl.iter
      (fun path lines ->
        List.iter
          (fun line ->
            send_debuggee
              ("BP " ^ string_of_int line ^ " 1 " ^ path))
          lines)
      breakpoints
  in
  (* Reader for the debuggee socket: STOP lines drive stopped events. *)
  let socket_reader fd =
    let channel = Unix.in_channel_of_descr (Unix.dup fd) in
    let rec loop () =
      let next =
        try Some (input_line channel) with
        | End_of_file -> None
        | Sys_error _ -> None
      in
      match next with
      | None -> ()
      | Some line ->
          let parts = String.split_on_char ' ' (String.trim line) in
          (match parts with
           | "STOP" :: file :: line_text :: func_parts ->
               let line_number =
                 match int_of_string_opt line_text with
                 | Some value -> value
                 | None -> 0
               in
               let func = String.concat " " func_parts in
               last_stop := Some (file, line_number, func);
               if !initial_sync_pending then begin
                 (* First stop (entry): hold the debuggee here until
                    configurationDone forwards breakpoints and
                    releases it — resuming earlier races ahead of
                    the client's setBreakpoints. *)
                 ()
               end else
                 send_event "stopped"
                   (Json.Obj
                      [
                        ("reason", Json.Str "breakpoint");
                        ("threadId", Json.Int 1);
                        ("allThreadsStopped", Json.Bool true);
                      ])
           | _ -> ());
          loop ()
    in
    (try loop () with Sys_error _ -> ());
    send_terminated () in
  let start_debuggee program =
    let program =
      if Filename.is_relative program then
        Filename.concat (Sys.getcwd ()) program
      else program
    in
    let pipe_in, pipe_out = Unix.pipe () in
    let dev_null =
      Unix.openfile "/dev/null" [ Unix.O_RDONLY ] 0o000
    in
    let env =
      Array.append (Unix.environment ())
        [| "PIA_DEBUG_SOCK=" ^ sock_path |]
    in
    let pid =
      Unix.create_process_env Sys.executable_name
        [| Sys.executable_name; "run"; "--debug"; program |]
        env dev_null pipe_out Unix.stderr
    in
    Unix.close pipe_out;
    Unix.close dev_null;
    debuggee_pid := Some pid;
    (* Forward program stdout as DAP output events. *)
    let stdout_reader () =
      let channel = Unix.in_channel_of_descr pipe_in in
      (try
         while true do
           let line = input_line channel in
           send_event "output"
             (Json.Obj
                [
                  ("category", Json.Str "stdout");
                  ("output", Json.Str (line ^ "\n"));
                ])
         done
       with End_of_file -> ());
      send_terminated ()
    in
    ignore (Thread.create stdout_reader ());
    (* Accept the debuggee connection (it connects at its first
       debug statement). *)
    let fd, _ = Unix.accept listen_fd in
    debuggee_fd := Some fd;
    ignore (Thread.create socket_reader fd)
  in
  let stop_debuggee () =
    send_debuggee "QUIT";
    (match !debuggee_pid with
     | Some pid -> (
         try Unix.kill pid Sys.sigterm with Unix.Unix_error _ -> ())
     | None -> ())
  in
  let respond_error request_seq command message =
    send_json
      (Json.Obj
         [
           ("seq", Json.Int (next_seq ()));
           ("type", Json.Str "response");
           ("request_seq", Json.Int request_seq);
           ("command", Json.Str command);
           ("success", Json.Bool false);
           ("message", Json.Str message);
         ])
  in
  let handle message =
    let command =
      Option.value ~default:"" (Option.bind (obj_get "command" message) as_string)
    in
    let request_seq =
      Option.value ~default:0 (Option.bind (obj_get "seq" message) as_int)
    in
    let arguments =
      match obj_get "arguments" message with
      | Some args -> args
      | None -> Json.Obj []
    in
    match command with
    | "initialize" ->
        respond_to request_seq command true
          (Some
             (Json.Obj
                [
                  ("supportsConfigurationDoneRequest", Json.Bool true);
                  ("supportsStepBack", Json.Bool false);
                ]))
    | "launch" | "attach" -> (
        match Option.bind (obj_get "program" arguments) as_string with
        | None ->
            respond_error request_seq command
              "launch requires a program path"
        | Some program ->
            (try start_debuggee program with
             | Unix.Unix_error (error, _, _) ->
                 respond_error request_seq command
                   ("cannot launch debuggee: "
                  ^ Unix.error_message error));
            respond_to request_seq command true None)
    | "setBreakpoints" -> (
        let source_path =
          match obj_get "source" arguments with
          | Some source -> (
              match obj_get "path" source with
              | Some (Json.Str path) -> path
              | _ -> "")
          | None -> ""
        in
        let lines =
          match obj_get "breakpoints" arguments with
          | Some (Json.Arr items) ->
              List.filter_map
                (fun item ->
                  match obj_get "line" item with
                  | Some (Json.Int line) -> Some line
                  | _ -> None)
                items
          | _ -> []
        in
        let previous =
          match Hashtbl.find_opt breakpoints source_path with
          | Some lines -> lines
          | None -> []
        in
        List.iter
          (fun line ->
            if not (List.mem line lines) then
              send_debuggee
                ("BP " ^ string_of_int line ^ " 0 " ^ source_path))
          previous;
        List.iter
          (fun line ->
            send_debuggee
              ("BP " ^ string_of_int line ^ " 1 " ^ source_path))
          lines;
        Hashtbl.replace breakpoints source_path lines;
        respond_to request_seq command true
          (Some
             (Json.Obj
                [
                  ( "breakpoints",
                    Json.Arr
                      (List.map
                         (fun line ->
                           Json.Obj
                             [
                               ("verified", Json.Bool true);
                               ("line", Json.Int line);
                             ])
                         lines) );
                ])))
    | "setExceptionBreakpoints" | "configurationDone" ->
        if command = "configurationDone" && !initial_sync_pending then begin
          initial_sync_pending := false;
          forward_all_breakpoints ();
          send_debuggee "GO"
        end;
        respond_to request_seq command true None
    | "threads" ->
        respond_to request_seq command true
          (Some
             (Json.Obj
                [
                  ( "threads",
                    Json.Arr
                      [
                        Json.Obj
                          [
                            ("id", Json.Int 1);
                            ("name", Json.Str "main");
                          ];
                      ] );
                ]))
    | "stackTrace" -> (
        let frames =
          match !last_stop with
          | None -> []
          | Some (file, line, func) ->
              [
                Json.Obj
                  [
                    ("id", Json.Int 1);
                    ("name", Json.Str (if func = "" then "main" else func));
                    ( "source",
                      Json.Obj
                        [
                          ("name", Json.Str (Filename.basename file));
                          ("path", Json.Str file);
                        ] );
                    ("line", Json.Int line);
                    ("column", Json.Int 1);
                  ];
              ]
        in
        respond_to request_seq command true
          (Some
             (Json.Obj
                [
                  ("stackFrames", Json.Arr frames);
                  ("totalFrames", Json.Int (List.length frames));
                ])))
    | "continue" ->
        initial_sync_pending := false;
        send_debuggee "CONT";
        respond_to request_seq command true
          (Some (Json.Obj [ ("allThreadsContinued", Json.Bool false) ]))
    | "next" | "stepIn" | "stepOut" | "pause" ->
        initial_sync_pending := false;
        send_debuggee "STEP";
        respond_to request_seq command true (Some (Json.Obj []))
    | "scopes" ->
        respond_to request_seq command true
          (Some (Json.Obj [ ("scopes", Json.Arr []) ]))
    | "variables" ->
        respond_to request_seq command true
          (Some (Json.Obj [ ("variables", Json.Arr []) ]))
    | "evaluate" ->
        respond_to request_seq command true
          (Some
             (Json.Obj
                [
                  ("result", Json.Str "");
                  ("variablesReference", Json.Int 0);
                ]))
    | "disconnect" ->
        stop_debuggee ();
        respond_to request_seq command true None;
        raise (Exit_adapter 0)
    | "loadedSources" ->
        respond_to request_seq command true
          (Some (Json.Obj [ ("sources", Json.Arr []) ]))
    | _ ->
        respond_error request_seq command
          ("unsupported debug command: " ^ command)
  in
  let rec loop () =
    match read_message () with
    | None -> 0
    | Some body -> (
        (try
           let message = Json.parse body in
           match obj_get "type" message with
           | Some (Json.Str "request") -> handle message
           | _ -> ()
         with
        | Json.Parse_error problem ->
            respond_error 0 "" ("parse error: " ^ problem)
        | Exit_adapter code -> raise (Exit_adapter code));
        loop ())
  in
  (try
     let code = loop () in
     stop_debuggee ();
     (try Unix.close listen_fd with Unix.Unix_error _ -> ());
     (try Sys.remove sock_path with Sys_error _ -> ());
     code
   with Exit_adapter code ->
     (try Unix.close listen_fd with Unix.Unix_error _ -> ());
     (try Sys.remove sock_path with Sys_error _ -> ());
     code)
