(* The external Austen backend: locating its executable, building its argument
   vector, and running it. Arguments are passed as an array, never through a
   shell, so paths and macro values reach Austen unchanged. *)

open Cn

let executable = "austen"

let install_hint =
  "cargo install austen --git https://github.com/ZippeyKeys12/austen --rev \
   652937954dbd16a03c37d184a8e2f54acc3972a5 --locked --features bennet,darcy"


(* The first executable regular file named [name] on [PATH]. An empty
   [PATH] entry names the current directory, as for the shell. *)
let find_executable ?(name = executable) () : string option =
  let is_executable path =
    try
      match (Unix.stat path).st_kind with
      | S_REG ->
        Unix.access path [ X_OK ];
        true
      | _ -> false
    with
    | Unix.Unix_error _ -> false
  in
  Option.value ~default:"" (Sys.getenv_opt "PATH")
  |> String.split_on_char ':'
  |> List.find_map (fun dir ->
    let path = Filename.concat (if String.equal dir "" then "." else dir) name in
    if is_executable path then Some path else None)


(* The compiler arguments that make Austen's build of [FILE] see the same
   source as CN's frontend, in the frontend's order ([Setup.cpp_str]): the
   testing macros, then the user's macros, include directories, and forced
   includes, then the macros the frontend always defines. Each option and its
   operand are separate arguments, as Austen requires. *)
let cflags (frontend : Frontend.args) : string list =
  let define macro = [ "-D"; Setup.macro_def macro ] in
  List.concat_map define (Frontend.test_macros @ frontend.macros)
  @ List.concat_map (fun dir -> [ "-I"; dir ]) frontend.incl_dirs
  @ List.concat_map (fun file -> [ "-include"; file ]) frontend.incl_files
  @ List.concat_map define Setup.frontend_macros


(* The largest [--max-generator-size] Austen accepts. *)
let max_generator_size_limit = 4294967296

(* `austen test` for selected functions with the given mode options. [--] ends
   Austen's options, so the specification and source are positional whatever
   their names. *)
let argv
      ~exe
      ~engine
      ~fns
      ~work
      ~check_heap_ownership
      ~max_generator_size
      ~cflags
      ~spec
      ~source
      mode_options
  : string list
  =
  [ exe;
    "test";
    "--engine=" ^ engine;
    "--function=" ^ String.concat "," fns;
    "--work=" ^ work
  ]
  @ mode_options
  @ (match max_generator_size with
     | None -> []
     | Some size -> [ "--max-generator-size=" ^ string_of_int size ])
  @ (if check_heap_ownership then [ "--check-heap-ownership" ] else [])
  @ List.map (fun flag -> "--cflag=" ^ flag) cflags
  @ [ "--"; spec; source ]


(* Native campaigns give every selected function its own budget. Keep findings beside
   the work directory instead of Austen's default [./crashes]. [exit_fast]
   ends the whole campaign at the first crash, so later functions go untested. *)
let campaign_options ~duration ~report ~crashes ~output_tyche ~seed ~exit_fast =
  [ "--function-duration=" ^ string_of_int duration;
    "--strict-duration";
    "--fail-on-crash";
    "--report=" ^ report;
    "--crashes=" ^ crashes
  ]
  @ (match seed with None -> [] | Some seed -> [ "--seed=" ^ seed ])
  @ (match output_tyche with None -> [] | Some path -> [ "--tyche=" ^ path ])
  @ if exit_fast then [ "--exit-fast" ] else []


(* The directories Austen files findings under, below [--crashes]. *)
let finding_kinds = [ "crash"; "postcondition-failing"; "hook-failing" ]

(* The signals that ask CN to stop: an interrupt, which CN reports as exit
   status 130, and the three that end it. SIGQUIT is among them because Austen
   runs in its own session, where the terminal's Ctrl-\ does not reach it. *)
let stop_signals = [ Sys.sigint; Sys.sigterm; Sys.sighup; Sys.sigquit ]

(* Run Austen in its own session. CN forwards each stop signal to that process
   group, including build tools and harness children, so none of them outlives
   CN: once a stopped Austen has exited, CN kills what is left of the group.
   It reports an interrupted run as exit status 130; after SIGTERM, SIGHUP or
   SIGQUIT it dies of the same signal itself. The close-on-exec pipe distinguishes a failed
   exec from an Austen process that exits unsuccessfully. *)
let run (argv : string list) : (Unix.process_status, string) result =
  flush_all ();
  let child = ref None in
  let interrupted = ref false in
  let terminated = ref None in
  let forward signal pid =
    try Unix.kill (-pid) signal with Unix.Unix_error (ESRCH, _, _) -> ()
  in
  let handler =
    Sys.Signal_handle
      (fun signal ->
        if signal = Sys.sigint then
          interrupted := true
        else if Option.is_none !terminated then
          terminated := Some signal;
        Option.iter (forward signal) !child)
  in
  let previous =
    List.map (fun signal -> (signal, Sys.signal signal handler)) stop_signals
  in
  (* A signal the caller ignores, as under nohup, stays ignored by CN and by
     Austen. *)
  let ignored =
    List.filter_map
      (function signal, Sys.Signal_ignore -> Some signal | _ -> None)
      previous
  in
  List.iter (fun signal -> Sys.set_signal signal Signal_ignore) ignored;
  let restore () =
    List.iter (fun (signal, behavior) -> Sys.set_signal signal behavior) previous
  in
  let rec wait pid =
    match Unix.waitpid [] pid with
    | _, status ->
      child := None;
      status
    | exception Unix.Unix_error (EINTR, _, _) -> wait pid
  in
  Fun.protect ~finally:restore (fun () ->
    try
      let reader, writer = Unix.pipe ~cloexec:true () in
      match Unix.fork () with
      | exception exn ->
        Unix.close reader;
        Unix.close writer;
        raise exn
      | 0 ->
        Unix.close reader;
        (try
           ignore (Unix.setsid ());
           List.iter
             (fun signal ->
                if not (List.mem Int.equal signal ignored) then
                  Sys.set_signal signal Signal_default)
             stop_signals;
           Unix.execvp (List.hd argv) (Array.of_list argv)
         with
         | Unix.Unix_error (err, _, _) ->
           let message = Unix.error_message err in
           (try
              ignore (Unix.write_substring writer message 0 (String.length message))
            with
            | Unix.Unix_error _ -> ());
           Unix._exit 127)
      | pid ->
        Unix.close writer;
        let startup_error =
          try
            Fun.protect
              ~finally:(fun () -> Unix.close reader)
              (fun () -> In_channel.input_all (Unix.in_channel_of_descr reader))
          with
          | exn ->
            (try Unix.kill pid Sys.sigkill with Unix.Unix_error (ESRCH, _, _) -> ());
            ignore (wait pid);
            raise exn
        in
        (* The pipe closes on exec, so the new process group exists before
           forwarding. Block the stop signals while transferring pending ones
           to the child to avoid sending the same signal twice. *)
        let mask = Unix.sigprocmask SIG_BLOCK stop_signals in
        child := Some pid;
        if !interrupted then forward Sys.sigint pid;
        Option.iter (fun signal -> forward signal pid) !terminated;
        ignore (Unix.sigprocmask SIG_SETMASK mask);
        let status = wait pid in
        (* Austen is gone; a harness that ignored the signal must not keep
           running, or keep writing to the output directory. *)
        if !interrupted || Option.is_some !terminated then forward Sys.sigkill pid;
        Option.iter
          (fun signal ->
             flush_all ();
             Sys.set_signal signal Signal_default;
             Unix.kill (Unix.getpid ()) signal)
          !terminated;
        if not (String.equal startup_error "") then
          Error startup_error
        else
          Ok
            (match status with
             | _ when !interrupted -> Unix.WEXITED 130
             | WSIGNALED signal when signal = Sys.sigint -> WEXITED 130
             | status -> status)
    with
    | Unix.Unix_error (err, _, _) -> Error (Unix.error_message err))


(* OCaml numbers the signals it knows with its own negative constants, which
   mean nothing to the user; any other signal keeps the system's number. *)
let signal_name signal =
  let known =
    [ (Sys.sigabrt, "SIGABRT");
      (Sys.sigalrm, "SIGALRM");
      (Sys.sigfpe, "SIGFPE");
      (Sys.sighup, "SIGHUP");
      (Sys.sigill, "SIGILL");
      (Sys.sigint, "SIGINT");
      (Sys.sigkill, "SIGKILL");
      (Sys.sigpipe, "SIGPIPE");
      (Sys.sigquit, "SIGQUIT");
      (Sys.sigsegv, "SIGSEGV");
      (Sys.sigterm, "SIGTERM");
      (Sys.sigusr1, "SIGUSR1");
      (Sys.sigusr2, "SIGUSR2");
      (Sys.sigchld, "SIGCHLD");
      (Sys.sigcont, "SIGCONT");
      (Sys.sigstop, "SIGSTOP");
      (Sys.sigtstp, "SIGTSTP");
      (Sys.sigttin, "SIGTTIN");
      (Sys.sigttou, "SIGTTOU");
      (Sys.sigvtalrm, "SIGVTALRM");
      (Sys.sigprof, "SIGPROF");
      (Sys.sigbus, "SIGBUS");
      (Sys.sigpoll, "SIGPOLL");
      (Sys.sigsys, "SIGSYS");
      (Sys.sigtrap, "SIGTRAP");
      (Sys.sigurg, "SIGURG");
      (Sys.sigxcpu, "SIGXCPU");
      (Sys.sigxfsz, "SIGXFSZ")
    ]
  in
  match List.assoc_opt Int.equal signal known with
  | Some name -> name
  | None -> "signal " ^ string_of_int signal


let string_of_status = function
  | Unix.WEXITED code -> Printf.sprintf "exited with status %d" code
  | Unix.WSIGNALED signal -> "was killed by " ^ signal_name signal
  | Unix.WSTOPPED signal -> "was stopped by " ^ signal_name signal
