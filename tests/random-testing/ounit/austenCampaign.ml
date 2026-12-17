(* Campaign results must be backed by a fresh, internally consistent Austen
   report. These fakes run no generator or native target. *)

open OUnit2
open AustenBuild

let fields = function
  | `Assoc fields -> fields
  | json -> assert_failure ("expected a JSON object: " ^ Yojson.Safe.to_string json)


let replace key value json = `Assoc ((key, value) :: List.remove_assoc key (fields json))

let remove key json = `Assoc (List.remove_assoc key (fields json))

(* Replace [key] inside the object at [path]. *)
let rec replace_in path key value json =
  match path with
  | [] -> replace key value json
  | outer :: rest ->
    replace outer (replace_in rest key value (List.assoc outer (fields json))) json


(* The process whose pid [pid_file] records has exited and been reaped. *)
let assert_reaped ~msg pid_file =
  let pid = int_of_string (read_file pid_file) in
  assert_bool
    msg
    (try
       Unix.kill pid 0;
       false
     with
     | Unix.Unix_error (ESRCH, _, _) -> true)


(* Includes ordinary parse/precondition rejections: these are allowed when
   inputs also reach the target and the oracle can check them. [functions]
   are the selected names with their dispatch IDs. *)
let report
      ?(functions = [ ("decrement", 1) ])
      ?(engine = "bennet")
      ?(duration = 10)
      ?(ownership = true)
      ?(confirmed = 0)
      ?(post_failed = 0)
      ?(seed = `Null)
      ?max_generator_size
      ()
  =
  let count = List.length functions in
  let function_rows =
    List.mapi
      (fun index (name, id) ->
         `Assoc
           [ ("id", `Int id);
             ("name", `String name);
             ("inputs", `Int 5);
             ("rejected", `Int 2);
             ("dispatched", `Int 3);
             ("crashes", `Int (if index = 0 then confirmed else 0));
             ("post_failed", `Int (if index = 0 then post_failed else 0));
             ("pre_failed", `Int 1);
             ("parse_rejected", `Int 1);
             ("gave_up", `Bool false);
             ("rejections", `Assoc [])
           ])
      functions
  in
  `Assoc
    [ ("schema_version", `Int 1);
      ("function", match functions with [ (name, _) ] -> `String name | _ -> `Null);
      ("functions", `List function_rows);
      ("engine", `String engine);
      ("budget", `String "function-seconds");
      ("duration", `Int (duration * count));
      ("seed", seed);
      ("function_selector", `Null);
      ("check_heap_ownership", `Bool ownership);
      ("effective_check_heap_ownership", `Bool ownership);
      ("status", `String "ok");
      ("stage", `String "complete");
      ("error", `Null);
      ("exit", `Int (if confirmed = 0 then 0 else 1));
      ("inputs", `Int (5 * count));
      ("rejected", `Int (2 * count));
      ("seen", `Int (5 * count));
      ("selected", `Int (5 * count));
      ("dispatched", `Int (3 * count));
      ( "oracle",
        `Assoc
          [ ("parse_rejected", `Int count);
            ("pre_passed", `Int (3 * count));
            ("pre_failed", `Int count);
            ("pre_unsupported", `Int 0);
            ("pre_internal_error", `Int 0);
            ("post_unsupported", `Int 0)
          ] );
      ("crashes", `Int confirmed);
      ( "findings",
        `Assoc
          [ ("unit", `String "crashing-executions");
            ("confirmed", `Int confirmed);
            ("capped", `Bool false);
            ("post_failed", `Int post_failed)
          ] );
      ( "provenance",
        `Assoc
          [ ( "configuration",
              `Assoc
                ([ ("engine", `String engine);
                   ("mode", `String "campaign");
                   ("duration_seconds", `Null);
                   ("function_duration_seconds", `Int duration);
                   ("seed", seed);
                   ("check_heap_ownership", `Bool ownership)
                 ]
                 @
                 match max_generator_size with
                 | Some size -> [ ("max_generator_size", `Int size) ]
                 | None -> []) )
          ] )
    ]


let assert_campaign_arguments
      ?(fn = "decrement")
      ?(engine = "bennet")
      ?(duration = 10)
      ?(ownership = true)
      ?seed
      ?output_tyche
      ?max_generator_size
      ?(exit_fast = false)
      ?spec
      t
  =
  let spec = Option.value spec ~default:(default_spec t) in
  let is_cflag = String.starts_with ~prefix:"--cflag=" in
  let expected_options =
    [ "test";
      "--engine=" ^ engine;
      "--function=" ^ fn;
      "--work=" ^ Filename.concat t.out "work";
      "--function-duration=" ^ string_of_int duration;
      "--strict-duration";
      "--fail-on-crash";
      "--report=" ^ report_path t;
      "--crashes=" ^ Filename.concat t.out "findings"
    ]
    @ (match seed with None -> [] | Some seed -> [ "--seed=" ^ seed ])
    @ (match output_tyche with None -> [] | Some path -> [ "--tyche=" ^ path ])
    @ (match max_generator_size with
       | None -> []
       | Some size -> [ "--max-generator-size=" ^ string_of_int size ])
    @ (if exit_fast then [ "--exit-fast" ] else [])
    @ if ownership then [ "--check-heap-ownership" ] else []
  in
  let rec split_options options = function
    | "--" :: positional -> (List.rev options, positional)
    | option :: rest -> split_options (option :: options) rest
    | [] -> assert_failure "Austen arguments have no positional-argument separator"
  in
  let options, positional = split_options [] (recorded_args t.args) in
  assert_equal ~printer:(String.concat "\n") [ spec; t.source ] positional;
  assert_equal
    ~msg:"compiler arguments changed order"
    ~printer:(String.concat "\n")
    (List.filter is_cflag (expected_argv t))
    (List.filter is_cflag options);
  assert_equal
    ~printer:(String.concat "\n")
    (List.sort String.compare expected_options)
    (List.sort String.compare (List.filter (fun arg -> not (is_cflag arg)) options))


(* A campaign with the given settings, each requested by its flag, reaches
   Austen with the matching arguments and accepts the matching report. *)
let forwards
      ?(engine = "bennet")
      ?(duration = 10)
      ?(ownership = true)
      ?seed
      ?max_generator_size
      ?(exit_fast = false)
      ?(output_tyche = false)
      ?(export_spec = false)
      ()
      _
  =
  with_setup
  @@ fun t ->
  let spec =
    if export_spec then Filename.concat t.dir "chosen spec.json" else default_spec t
  in
  let output_tyche =
    if output_tyche then Some (Filename.concat t.dir "chosen tyche.jsonl") else None
  in
  let flag present args = if present then args else [] in
  let extra =
    flag (duration <> 10) [ "--until-timeout=" ^ string_of_int duration ]
    @ flag (not ownership) [ "--without-ownership-checking" ]
    @ flag export_spec [ "--export-spec-json"; spec ]
    @ flag exit_fast [ "--exit-fast" ]
    @ (match seed with Some seed -> [ "--seed=" ^ seed ] | None -> [])
    @ (match output_tyche with Some path -> [ "--output-tyche"; path ] | None -> [])
    @
    match max_generator_size with
    | Some size -> [ "--max-generator-size=" ^ string_of_int size ]
    | None -> []
  in
  let seed_json = match seed with Some seed -> `Intlit seed | None -> `Null in
  install_report
    t
    (report ~engine ~duration ~ownership ~seed:seed_json ?max_generator_size ());
  run ~engine ~extra t |> assert_status 0;
  assert_bool "the specification was not exported" (Sys.file_exists spec);
  assert_bool
    "an extra specification was exported"
    (Bool.equal export_spec (not (Sys.file_exists (default_spec t))));
  assert_bool "the campaign report was not retained" (Sys.file_exists (report_path t));
  assert_campaign_arguments
    ~engine
    ~duration
    ~ownership
    ?seed
    ?output_tyche
    ?max_generator_size
    ~exit_fast
    ~spec
    t


let finding_is_reported _ =
  with_setup
  @@ fun t ->
  install_report ~exit_code:1 t (report ~confirmed:1 ~post_failed:1 ());
  run t |> assert_status 1


let rejected_report ?(extra = []) ?exit_code contents _ =
  with_setup
  @@ fun t ->
  install_fake_austen ~report:contents ?exit_code ~bin:t.bin ~args:t.args ();
  let ((_, stderr) as result) = run ~extra t in
  assert_status 2 result;
  assert_bool "report failure had no diagnostic" (String.length stderr > 0)


let missing_report _ = with_setup @@ fun t -> run t |> assert_status 2

let stale_report_is_not_reused _ =
  with_setup
  @@ fun t ->
  install_report t (report ());
  run t |> assert_status 0;
  assert_bool "the first report was not written" (Sys.file_exists (report_path t));
  install_fake_austen ~bin:t.bin ~args:t.args ();
  run t |> assert_status 2;
  assert_bool "the old report remains" (not (Sys.file_exists (report_path t)))


(* A run that fails before Austen starts still removes the earlier report
   and Austen's findings, and keeps what is not Austen's. *)
let early_failure_removes_earlier_results _ =
  with_setup
  @@ fun t ->
  install_report t (report ());
  run t |> assert_status 0;
  let findings = Filename.concat t.out "findings" in
  let crash = Filename.concat (Filename.concat findings "crash") "input" in
  let kept = Filename.concat findings "notes" in
  Sys.mkdir (Filename.dirname crash) 0o755;
  write_file crash "earlier";
  write_file kept "mine";
  Sys.remove t.args;
  write_file t.source "#error deliberate preprocessing failure\n";
  run t |> assert_status 2;
  assert_bool "Austen ran" (not (Sys.file_exists t.args));
  assert_bool "the earlier report remains" (not (Sys.file_exists (report_path t)));
  assert_bool "an earlier finding remains" (not (Sys.file_exists crash));
  assert_bool "a file that is not Austen's was removed" (Sys.file_exists kept)


(* A findings directory that is a symbolic link leads outside the output
   directory: the campaign is refused, and nothing behind the link is removed. *)
let linked_findings_are_not_followed _ =
  with_setup
  @@ fun t ->
  let elsewhere = Filename.concat t.dir "elsewhere" in
  let crash = Filename.concat (Filename.concat elsewhere "crash") "input" in
  Sys.mkdir elsewhere 0o755;
  Sys.mkdir (Filename.dirname crash) 0o755;
  write_file crash "not this campaign's";
  Sys.mkdir t.out 0o755;
  Unix.symlink elsewhere (Filename.concat t.out "findings");
  let status, stderr = run t in
  assert_status 2 (status, stderr);
  assert_contains ~needle:"the findings directory is a symbolic link" stderr;
  assert_bool "a file behind the link was removed" (Sys.file_exists crash);
  assert_bool "Austen ran" (not (Sys.file_exists t.args))


(* The Tyche path is Austen's to write, so it must not be the source. *)
let tyche_cannot_replace_source _ =
  with_setup
  @@ fun t ->
  let original = read_file t.source in
  let status, stderr = run ~extra:[ "--output-tyche"; t.source ] t in
  assert_status 2 (status, stderr);
  assert_contains ~needle:"the Tyche path is the input file" stderr;
  assert_equal original (read_file t.source);
  assert_bool "Austen ran" (not (Sys.file_exists t.args))


let child_status ?signal ?exit_code ?needle expected _ =
  with_setup ?signal ?exit_code
  @@ fun t ->
  let status, stderr = run t in
  assert_status expected (status, stderr);
  Option.iter (fun needle -> assert_contains ~needle stderr) needle


(* The fake sends [signal] to CN itself, then records the forwarded signal. Its
   fallback exits promptly even if CN fails to forward it. An interrupt makes
   CN exit 130; SIGTERM, SIGHUP and SIGQUIT make it wait for Austen and then die of the
   same signal. *)
let parent_signal_is_forwarded_and_reaped signal expected _ =
  with_setup
  @@ fun t ->
  let marker = Filename.concat t.dir "signal received" in
  let child_pid = Filename.concat t.dir "child pid" in
  let handler = Printf.sprintf "printf received > %s; exit 130" (Filename.quote marker) in
  write_file
    (Filename.concat t.bin "austen")
    (Printf.sprintf
       "#!/bin/sh\n\
        printf '%%s' \"$$\" > %s\n\
        trap %s %s\n\
        kill -%s \"$PPID\"\n\
        sleep 2\n\
        exit 7\n"
       (Filename.quote child_pid)
       (Filename.quote handler)
       signal
       signal);
  let status, stderr = run t in
  assert_equal ~printer:SpecExport.string_of_process_status ~msg:stderr expected status;
  assert_bool ("CN did not forward SIG" ^ signal ^ " to Austen") (Sys.file_exists marker);
  assert_reaped ~msg:"the signalled Austen process was not reaped" child_pid


(* A signal the caller ignores, as SIGHUP under nohup or SIGINT for a shell's
   background job, stays ignored in CN and in Austen: the fake sends it to
   both and still reaches its own exit status. *)
let ignored_signal_stays_ignored name signal _ =
  with_setup
  @@ fun t ->
  write_file
    (Filename.concat t.bin "austen")
    (Printf.sprintf "#!/bin/sh\nkill -%s \"$PPID\"\nkill -%s $$\nexit 7\n" name name);
  let previous = Sys.signal signal Signal_ignore in
  let status, stderr =
    Fun.protect ~finally:(fun () -> Sys.set_signal signal previous) (fun () -> run t)
  in
  assert_status 2 (status, stderr);
  assert_contains ~needle:"exited with status 7" stderr


(* Austen's compiler and harness processes share its isolated group. A child
   that interrupts CN must receive the forwarded signal itself, before its
   fallback returns, and be reaped by its supervising fake Austen. *)
let interruption_reaches_descendants _ =
  with_setup
  @@ fun t ->
  let marker = Filename.concat t.dir "descendant interrupted" in
  let child_pid = Filename.concat t.dir "descendant pid" in
  let handler =
    Printf.sprintf "printf interrupted > %s; exit 130" (Filename.quote marker)
  in
  let descendant =
    Printf.sprintf
      "printf '%%s' \"$$\" > %s\ntrap %s INT\nkill -INT \"$1\"\nsleep 2\nexit 7\n"
      (Filename.quote child_pid)
      (Filename.quote handler)
  in
  write_file
    (Filename.concat t.bin "austen")
    (Printf.sprintf
       "#!/bin/sh\ntrap 'exit 130' INT\n/bin/sh -c %s ignored \"$PPID\"\nexit 7\n"
       (Filename.quote descendant));
  run t |> assert_status 130;
  assert_bool "CN did not forward SIGINT to Austen's descendant" (Sys.file_exists marker);
  assert_reaped ~msg:"Austen's descendant remains after interruption" child_pid


(* A descendant that ignores the interrupt, as a shell's background job does,
   is killed once Austen has exited. *)
let interruption_kills_deaf_descendants _ =
  with_setup
  @@ fun t ->
  let child_pid = Filename.concat t.dir "descendant pid" in
  let descendant =
    Printf.sprintf
      "trap '' INT\nprintf '%%s' \"$$\" > %s\nexec sleep 30\n"
      (Filename.quote child_pid)
  in
  write_file
    (Filename.concat t.bin "austen")
    (Printf.sprintf
       "#!/bin/sh\n\
        trap 'exit 130' INT\n\
        /bin/sh -c %s &\n\
        while [ ! -s %s ]; do sleep 0.05; done\n\
        kill -INT \"$PPID\"\n\
        wait\n\
        exit 7\n"
       (Filename.quote descendant)
       (Filename.quote child_pid));
  run t |> assert_status 130;
  let pid = int_of_string (read_file child_pid) in
  (* The kill is asynchronous, and the orphan is reaped by init. *)
  let rec gone tries =
    match Unix.kill pid 0 with
    | () ->
      tries > 0
      &&
      (Unix.sleepf 0.05;
       gone (tries - 1))
    | exception Unix.Unix_error (ESRCH, _, _) -> true
  in
  let survived = not (gone 60) in
  if survived then Unix.kill pid Sys.sigkill;
  assert_bool "a descendant that ignores SIGINT outlived CN" (not survived)


let invalid_count flag value _ =
  with_setup
  @@ fun t ->
  write_file t.source "#error the value must be checked before preprocessing\n";
  run ~extra:[ flag ^ "=" ^ value ] t |> assert_status 124;
  assert_no_build t


let preparation_failure contents _ =
  with_setup
  @@ fun t ->
  write_file t.source contents;
  run t |> assert_status 2;
  assert_no_build t


(* A run rejected for conflicting paths leaves the earlier results alone. *)
let report_cannot_replace_spec _ =
  with_setup
  @@ fun t ->
  install_report t (report ());
  run t |> assert_status 0;
  let earlier = read_file (report_path t) in
  Sys.remove t.args;
  let ((_, stderr) as result) = run ~extra:[ "--export-spec-json"; report_path t ] t in
  assert_status 2 result;
  assert_contains ~needle:"conflicts with the campaign report" stderr;
  assert_bool "Austen ran with a conflicting report path" (not (Sys.file_exists t.args));
  assert_equal
    ~msg:"the earlier report was overwritten"
    earlier
    (read_file (report_path t))


let tyche_cannot_replace path _ =
  with_setup
  @@ fun t ->
  let ((_, stderr) as result) = run ~extra:[ "--output-tyche"; path t ] t in
  assert_status 2 result;
  assert_contains ~needle:"the Tyche path conflicts" stderr;
  assert_bool "Austen ran with a conflicting Tyche path" (not (Sys.file_exists t.args))


(* One report per distinct validation rule. *)
(* The paths given conflict whether or not an output directory is. *)
let tyche_cannot_replace_spec_without_output_dir _ =
  with_setup
  @@ fun t ->
  let path = Filename.concat t.dir "both.json" in
  let ((_, stderr) as result) =
    run_cn_test
      ~path_prefix:t.bin
      ([ "bennet";
         "--only=decrement";
         "--export-spec-json";
         path;
         "--output-tyche";
         path
       ]
       @ source_flags ~source:t.source)
  in
  assert_status 2 result;
  assert_contains ~needle:"the Tyche path conflicts" stderr;
  assert_bool "Austen ran with a conflicting Tyche path" (not (Sys.file_exists t.args))


(* A link to a report that does not exist yet is still the report. *)
let dangling_link_to_report t =
  let link = Filename.concat t.dir "link.json" in
  Unix.symlink (report_path t) link;
  link


let linked_spec_cannot_replace_report _ =
  with_setup
  @@ fun t ->
  let ((_, stderr) as result) =
    run ~extra:[ "--export-spec-json"; dangling_link_to_report t ] t
  in
  assert_status 2 result;
  assert_contains ~needle:"conflicts with the campaign report" stderr;
  assert_bool "Austen ran with a conflicting report path" (not (Sys.file_exists t.args));
  assert_bool "the specification was written" (not (Sys.file_exists (report_path t)))


(* A path below a directory that does not exist yet is not a conflict: the
   Tyche path goes to Austen as given, and a specification that cannot be
   written there is reported plainly. *)
let missing_parent_is_not_a_conflict _ =
  with_setup
  @@ fun t ->
  let path = Filename.concat (Filename.concat t.out "new dir") "file.json" in
  install_report t (report ());
  run ~extra:[ "--output-tyche"; path ] t |> assert_status 0;
  assert_bool
    "the Tyche path was not forwarded"
    (List.mem ("--tyche=" ^ path) (recorded_args t.args));
  Sys.remove t.args;
  let ((_, stderr) as result) = run ~extra:[ "--export-spec-json"; path ] t in
  assert_status 2 result;
  assert_contains ~needle:"cannot write the specification" stderr;
  assert_bool "Austen ran without a specification" (not (Sys.file_exists t.args))


let malformed_reports =
  let base = report () in
  [ ("malformed JSON", "{broken"); ("non-object JSON", "[]") ]
  @ List.map
      (fun (name, json) -> (name, Yojson.Safe.to_string json))
      [ ("missing schema version", remove "schema_version" base);
        ("unknown schema version", replace "schema_version" (`Int 2) base);
        ("wrong function", replace "function" (`String "increment") base);
        ("wrong engine", replace "engine" (`String "darcy") base);
        ("unbounded budget", replace "budget" (`String "unbounded") base);
        ("missing timing provenance", remove "provenance" base);
        ("disabled requested ownership", replace "check_heap_ownership" (`Bool false) base);
        ( "disabled effective ownership",
          replace "effective_check_heap_ownership" (`Bool false) base );
        ("error status", replace "status" (`String "error") base);
        ("unfinished stage", replace "stage" (`String "compile-target") base);
        ("non-null error", replace "error" (`Assoc []) base);
        ("wrong reported exit", replace "exit" (`Int 1) base);
        ("findings behind a clean exit", replace "exit" (`Int 0) (report ~confirmed:1 ()));
        ("zero dispatched inputs", replace "dispatched" (`Int 0) base);
        ("negative dispatched count", replace "dispatched" (`Int (-1)) base);
        ("fractional dispatched count", replace "dispatched" (`Float 3.) base);
        ( "zero successful preconditions",
          replace_in [ "oracle" ] "pre_passed" (`Int 0) base );
        ( "unsupported preconditions",
          replace_in [ "oracle" ] "pre_unsupported" (`Int 1) base );
        ( "internal oracle error",
          replace_in [ "oracle" ] "pre_internal_error" (`Int 1) base );
        ("inconsistent dispatch tally", replace "selected" (`Int 2) base);
        ("inconsistent oracle tally", replace_in [ "oracle" ] "pre_failed" (`Int 4) base);
        ("inconsistent crash tally", replace "crashes" (`Int 1) base);
        ( "invalid findings unit",
          replace_in [ "findings" ] "unit" (`String "unknown") base )
      ]


let suite =
  "austen campaigns"
  >::: [ "runs bennet with a ten-second budget" >:: forwards ();
         "runs darcy with a ten-second budget" >:: forwards ~engine:"darcy" ();
         "forwards duration and ownership opt-out"
         >:: forwards ~duration:3 ~ownership:false ();
         "uses --export-spec-json" >:: forwards ~export_spec:true ();
         "forwards --output-tyche" >:: forwards ~output_tyche:true ();
         "forwards --max-generator-size" >:: forwards ~max_generator_size:32 ();
         "forwards the largest seed" >:: forwards ~seed:"18446744073709551615" ();
         "forwards --exit-fast" >:: forwards ~exit_fast:true ();
         "rejects an incorrect reported generator size"
         >:: rejected_report
               ~extra:[ "--max-generator-size=32" ]
               (Yojson.Safe.to_string (report ~max_generator_size:100 ()));
         "rejects an incorrect reported seed"
         >:: rejected_report
               ~extra:[ "--seed=0" ]
               (Yojson.Safe.to_string (report ~seed:(`Int 1) ()));
         "rejects a zero generator size" >:: invalid_count "--max-generator-size" "0";
         "rejects an oversized generator size"
         >:: invalid_count "--max-generator-size" "4294967297";
         "rejects a negative seed" >:: invalid_count "--seed" "-1";
         "rejects an overflowing seed" >:: invalid_count "--seed" "18446744073709551616";
         "rejects a zero duration" >:: invalid_count "--until-timeout" "0";
         "reports a confirmed finding" >:: finding_is_reported;
         "requires a report after success" >:: missing_report;
         "never reuses an earlier report" >:: stale_report_is_not_reused;
         "removes earlier results when it fails early"
         >:: early_failure_removes_earlier_results;
         "preserves interruption status" >:: child_status ~exit_code:130 130;
         "preserves SIGINT" >:: child_status ~signal:"INT" 130;
         "reports unexpected child signals" >:: child_status ~signal:"TERM" 2;
         "reports an unexpected child exit" >:: child_status ~exit_code:3 2;
         "names the signal that killed Austen"
         >:: child_status ~signal:"SEGV" ~needle:"was killed by SIGSEGV" 2;
         "refuses a findings directory that is a symbolic link"
         >:: linked_findings_are_not_followed;
         "rejects a Tyche path that is the source" >:: tyche_cannot_replace_source;
         "forwards parent SIGINT and reaps Austen"
         >:: parent_signal_is_forwarded_and_reaped "INT" (WEXITED 130);
         "forwards parent SIGTERM and reaps Austen"
         >:: parent_signal_is_forwarded_and_reaped "TERM" (WSIGNALED Sys.sigterm);
         "forwards parent SIGHUP and reaps Austen"
         >:: parent_signal_is_forwarded_and_reaped "HUP" (WSIGNALED Sys.sighup);
         "forwards parent SIGQUIT and reaps Austen"
         >:: parent_signal_is_forwarded_and_reaped "QUIT" (WSIGNALED Sys.sigquit);
         "leaves an ignored SIGHUP ignored"
         >:: ignored_signal_stays_ignored "HUP" Sys.sighup;
         "leaves an ignored SIGINT ignored"
         >:: ignored_signal_stays_ignored "INT" Sys.sigint;
         "forwards SIGINT to Austen descendants" >:: interruption_reaches_descendants;
         "kills descendants that ignore SIGINT" >:: interruption_kills_deaf_descendants;
         "reports a preprocessing failure"
         >:: preparation_failure "#error deliberate preprocessing failure\n";
         "reports a specification type error"
         >:: preparation_failure
               "int decrement(int x)\n/*@ ensures return == true; @*/\n{ return x; }\n";
         "rejects a specification path that is the report, changing nothing"
         >:: report_cannot_replace_spec;
         "rejects a Tyche path that is the report" >:: tyche_cannot_replace report_path;
         "rejects a Tyche path that is the given specification"
         >:: tyche_cannot_replace_spec_without_output_dir;
         "rejects a specification link to the report"
         >:: linked_spec_cannot_replace_report;
         "rejects a Tyche link to the report"
         >:: tyche_cannot_replace dangling_link_to_report;
         "accepts a path below a missing directory" >:: missing_parent_is_not_a_conflict;
         "rejects a Tyche path that is the specification"
         >:: tyche_cannot_replace (fun t -> Filename.concat t.out "spec.json")
       ]
       @ List.map
           (fun (name, contents) -> name >:: rejected_report contents)
           malformed_reports
