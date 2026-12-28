(* Shared infrastructure for the `cn test` engine subcommands. *)

open Cn

(* An engine's flags are a config updater over the config built from the
   common flags. *)
type engine_flags = TestGeneration.config -> TestGeneration.config

(* The flags a testing command forwards. The rest are parsed but not yet
   forwarded (see [mk_term]). *)
type invocation =
  { engine : TestGeneration.engine;
    frontend : Frontend.args;
    print_steps : bool;
    output_dir : string option;
    only : string list;
    skip : string list;
    dont_run : bool;
    export_spec_json : string option;
    output_tyche : string option;
    until_timeout : int option;
    seed : string option;
    exit_fast : bool;
    max_generator_size : int option;
    without_ownership_checking : bool;
    fulminate : Instrumented.options option
  }

(* Remove [path] and everything below it, without following symbolic links. *)
let rec remove_tree path =
  match (Unix.lstat path).st_kind with
  | S_DIR ->
    Array.iter (fun entry -> remove_tree (Filename.concat path entry)) (Sys.readdir path);
    Unix.rmdir path
  | _ -> Unix.unlink path
  | exception Unix.Unix_error ((ENOENT | ENOTDIR), _, _) -> ()


(* Export the complete module once, then let Austen build or test the selected
   roots in one invocation. Austen is located before the frontend runs, so a missing
   Austen creates no output. A campaign first removes the results of an earlier
   one in the same output directory, so that however this run ends, they
   cannot be read as its outcome. *)
let prepare (inv : invocation) : unit =
  let name = TestGeneration.Config.cli_name inv.engine in
  let fail fmt =
    Printf.ksprintf
      (fun msg ->
         Printf.eprintf "cn test %s: %s\n" name msg;
         exit 2)
      fmt
  in
  let in_dir dir =
    ( Option.value inv.export_spec_json ~default:(Filename.concat dir "spec.json"),
      Filename.concat dir "report.json",
      Filename.concat dir "findings" )
  in
  try
    (* Reject conflicting paths before changing anything in the output
       directory. Without [--output-dir] the directory will be new, and only
       the paths given can conflict. *)
    let outputs = Option.map in_dir inv.output_dir in
    let spec =
      match outputs with Some (spec, _, _) -> Some spec | None -> inv.export_spec_json
    in
    let refuse_symlink what path =
      match (Unix.lstat path).st_kind with
      | S_LNK -> fail "the %s is a symbolic link, which is not followed: %s" what path
      | _ | (exception Unix.Unix_error _) -> ()
    in
    let fulminate_files =
      match (inv.fulminate, inv.output_dir, inv.frontend.files) with
      | Some _, Some dir, [ source ] ->
        let c, obj = Instrumented.paths dir source in
        [ ("Fulminate C file", c); ("Fulminate object file", obj) ]
      | _ -> []
    in
    let named what = Option.map (fun path -> (what, path)) in
    let written =
      List.filter_map
        Fun.id
        [ named "Tyche" inv.output_tyche; named "specification" spec ]
      @ fulminate_files
    in
    (* An output that is an input, directly or through a link, would replace
       the source it is exported from. *)
    List.iter
      (fun (what, path) ->
         match Frontend.input_at inv.frontend path with
         | Some input ->
           fail "the %s path is the input file %s; refusing to overwrite it." what input
         | None -> ())
      written;
    let rec refuse_conflicts = function
      | [] -> ()
      | (what, path) :: rest ->
        List.iter
          (fun (other, other_path) ->
             if Frontend.same_file path other_path then
               fail "the %s path conflicts with the %s: %s" what other path)
          rest;
        refuse_conflicts rest
    in
    let report =
      match outputs with
      | Some (_, report, _) when not inv.dont_run -> [ ("campaign report", report) ]
      | _ -> []
    in
    refuse_conflicts (written @ report);
    List.iter (fun (what, path) -> refuse_symlink what path) fulminate_files;
    if not inv.dont_run then (
      (* Clearing or filling a findings directory that is a symbolic link
         would remove and write files outside the output directory. *)
      Option.iter
        (fun (_, _, findings) -> refuse_symlink "findings directory" findings)
        outputs;
      (* The earlier report, including a dangling symlink, and Austen's
         findings. Anything else in the findings directory is not Austen's and
         is kept. *)
      Option.iter
        (fun (_, report, findings) ->
           (try Unix.unlink report with Unix.Unix_error ((ENOENT | ENOTDIR), _, _) -> ());
           List.iter
             (fun kind -> remove_tree (Filename.concat findings kind))
             Austen.finding_kinds)
        outputs);
    let exe =
      match Austen.find_executable () with
      | Some exe -> exe
      | None ->
        fail
          "could not find '%s' on PATH, which is required to build tests.\n\
           Install it with '%s'."
          Austen.executable
          Austen.install_hint
    in
    let instrumentation =
      Option.map (fun opts -> (opts, Instrumented.preprocessed_file ())) inv.fulminate
    in
    let frontend =
      if Option.is_some instrumentation then
        { inv.frontend with macros = Instrumented.macros @ inv.frontend.macros }
      else
        inv.frontend
    in
    Frontend.with_checked_program
      ?save_cpp:(Option.map snd instrumentation)
      ~error_exit_code:2
      frontend
      ~f:(fun ~filename:source ~cerb_conf ~prog5 ~ail_prog ~statement_locs:_ ~paused ->
        let _, sigma = ail_prog in
        (* Prepare the complete module before root selection so selector
           positions are independent of --only/--skip; write it only after a
           valid selection so a rejected run creates no output. *)
        let specs = TestGeneration.prepare_specs ~filename:source sigma prog5 paused in
        let fns =
          TestGeneration.functions_under_test
            ~with_warning:true
            ~skip_and_only:(inv.skip, inv.only)
            sigma
            prog5
            paused
          |> List.map TestGeneration.function_name
          |> function [] -> fail "no functions were selected for testing." | fns -> fns
        in
        let cannot_export fn =
          fail "selected function %s could not be exported for Austen." fn
        in
        let specs =
          match specs with Some specs -> specs | None -> cannot_export (List.hd fns)
        in
        let exported = TestGeneration.exported_functions specs in
        let functions =
          List.map
            (fun fn ->
               match List.assoc_opt String.equal fn exported with
               | Some id -> (fn, id)
               | None -> cannot_export fn)
            fns
        in
        let output_dir =
          Common.mk_dir_if_not_exist_maybe_tmp
            ~mktemp:true
            ~print_steps:inv.print_steps
            ~print_temporary_dir:false
            (Common.Test inv.engine)
            inv.output_dir
        in
        let spec, report, findings = in_dir output_dir in
        let work = Filename.concat output_dir "work" in
        let mkdir dir =
          ignore
            (Common.mk_dir_if_not_exist_maybe_tmp
               ~mktemp:false
               ~print_steps:inv.print_steps
               (Common.Test inv.engine)
               (Some dir))
        in
        mkdir work;
        if not inv.dont_run then mkdir findings;
        (try TestGeneration.write_specs ~path:spec specs with
         | Sys_error msg -> fail "cannot write the specification: %s" msg);
        let duration = Option.value inv.until_timeout ~default:10 in
        let check_heap_ownership = not inv.without_ownership_checking in
        let source, cflags =
          match instrumentation with
          | None -> (source, Austen.cflags inv.frontend)
          | Some (opts, pp_file) ->
            ( Instrumented.prepare
                ~print_steps:inv.print_steps
                ~source
                ~cc:inv.frontend.cc
                ~output_dir
                ~without_ownership_checking:inv.without_ownership_checking
                ~cerb_conf
                ~ail_prog
                ~prog5
                opts
                pp_file,
              [] )
        in
        let names = String.concat ", " fns in
        let error fmt =
          Printf.ksprintf
            (fun msg ->
               let suffix =
                 if inv.dont_run then "" else Printf.sprintf " (report: %s)" report
               in
               Printf.eprintf "cn test %s: %s: %s%s\n" name names msg suffix;
               exit 2)
            fmt
        in
        let argv =
          Austen.argv
            ~exe
            ~engine:name
            ~fns
            ~work
            ~check_heap_ownership
            ~max_generator_size:inv.max_generator_size
            ~cflags
            ~spec
            ~source
        in
        let argv, handle =
          if inv.dont_run then
            ( argv [ "--build-only" ],
              function
              | Unix.WEXITED 0 ->
                Printf.printf "Built the harness for %s in %s\n" names work;
                0
              | status ->
                error
                  "'%s' %s while building the harness for %s."
                  exe
                  (Austen.string_of_status status)
                  names )
          else
            ( argv
                (Austen.campaign_options
                   ~duration
                   ~report
                   ~crashes:findings
                   ~output_tyche:inv.output_tyche
                   ~seed:inv.seed
                   ~exit_fast:inv.exit_fast),
              fun status ->
                match
                  AustenReport.validate
                    ~path:report
                    { engine = name;
                      functions;
                      duration;
                      seed = inv.seed;
                      max_generator_size = inv.max_generator_size;
                      check_heap_ownership
                    }
                    status
                with
                | Ok (code, untested) ->
                  List.iter
                    (fun fn ->
                       Printf.eprintf
                         "cn test %s: warning: the campaign dispatched zero inputs for \
                          %s, so it was not tested (report: %s)\n"
                         name
                         fn
                         report)
                    untested;
                  code
                | Error msg -> error "%s" msg )
        in
        if inv.print_steps then
          print_endline
            ("Running: " ^ Filename.quote_command (List.hd argv) (List.tl argv));
        if Option.is_some instrumentation then
          Instrumented.exclude_memory_from_core_dumps ();
        let code =
          match Austen.run argv with
          | Error msg -> error "could not run '%s': %s" exe msg
          | Ok (WEXITED 130) -> 130
          | Ok status -> handle status
        in
        if code <> 0 then exit code;
        Ok ())
  with
  | Sys.Break -> exit 130
  | exn -> fail "could not prepare or run tests: %s" (Printexc.to_string exn)


(* Lucas is unsupported. Bennet and Darcy use Austen for both builds and
   bounded campaigns. *)
let run (inv : invocation) : unit =
  let name = TestGeneration.Config.cli_name inv.engine in
  match inv.engine with
  | Lucas ->
    Printf.eprintf "cn test %s: the Lucas engine is not supported.\n" name;
    exit 2
  | Bennet | Darcy ->
    (* An interrupt the caller ignores, as for a shell's background job, stays
       ignored. *)
    (match Sys.signal Sys.sigint Signal_ignore with
     | Signal_ignore -> ()
     | _ -> Sys.catch_break true);
    prepare inv


open Cmdliner

(* Section titles for grouping a test engine's flags in `--help`/man output, so
   related flags read consistently across the engine subcommands. *)
let s_generation = "GENERATION OPTIONS"

let s_selection = "SELECTION OPTIONS"

let s_output = "OUTPUT OPTIONS"

let s_compilation = "COMPILATION OPTIONS"

let s_logging = "LOGGING & DIAGNOSTICS"

(* Where a test engine's experimental flag is filed in `--help`: under its
   natural [section] on experimental engines, hidden (omitted from help/man via
   [Manpage.s_none]) on stable ones. An experimental engine is already flagged
   as not-for-general-use, so its help surfaces every knob beside its stable
   siblings; a stable engine presents a clean, stable-only help. *)
let experimental_docs (engine : TestGeneration.engine) (section : string) : string =
  if TestGeneration.Config.is_experimental engine then section else Manpage.s_none


(* Ordered section headers for a test engine's man page. [extra] are
   engine-specific sections (e.g. SMT / abstract interpretation) shown after the
   shared ones. Experimental flags are filed under these same natural sections
   (see [experimental_docs]), so there is no separate experimental section. *)
let man_sections ~(extra : string list) : Manpage.block list =
  let shared = [ s_generation; s_selection; s_output; s_compilation; s_logging ] in
  List.map (fun s -> `S s) (shared @ extra @ [ Common.s_cn ])


(* Parse size value with optional suffix (k/K for KB, m/M for MB, g/G for GB) *)
let parse_size_value s =
  let len = String.length s in
  if len = 0 then
    Error (`Msg "Size value cannot be empty")
  else (
    let last_char = String.get s (len - 1) in
    let value_str, multiplier =
      match last_char with
      | 'k' | 'K' -> (String.sub s 0 (len - 1), 1024)
      | 'm' | 'M' -> (String.sub s 0 (len - 1), 1024 * 1024)
      | 'g' | 'G' -> (String.sub s 0 (len - 1), 1024 * 1024 * 1024)
      | '0' .. '9' -> (s, 1)
      | _ -> ("", 0)
      (* Invalid suffix *)
    in
    if multiplier = 0 then
      Error
        (`Msg
            (Printf.sprintf
               "Invalid size suffix in '%s'. Use k/K, m/M, g/G, or no suffix."
               s))
    else (
      match int_of_string_opt value_str with
      | Some n when n > 0 ->
        (* Check for overflow *)
        if n > max_int / multiplier then
          Error (`Msg (Printf.sprintf "Size value '%s' is too large" s))
        else
          Ok (n * multiplier)
      | Some _ -> Error (`Msg (Printf.sprintf "Size value must be positive: '%s'" s))
      | None -> Error (`Msg (Printf.sprintf "Invalid size value: '%s'" s))))


let size_converter = Arg.conv (parse_size_value, fun ppf n -> Format.fprintf ppf "%d" n)

(* Flags shared by all engines *)
module Flags = struct
  let print_steps =
    let doc =
      "Print successful stages, such as directory creation, compilation and linking."
    in
    Arg.(value & flag & info ~docs:s_output [ "print-steps" ] ~doc)


  let output_dir =
    let doc = "Place generated tests in the provided directory" in
    Arg.(
      value
      & opt (some string) None
      & info ~docs:s_output [ "output-dir" ] ~docv:"DIR" ~doc)


  let only =
    let doc = "Only test this function (or comma-separated names)" in
    Term.(
      const List.concat
      $ Arg.(value & opt_all (list string) [] & info ~docs:s_selection [ "only" ] ~doc))


  let skip =
    let doc = "Skip testing of this function (or comma-separated names)" in
    Term.(
      const List.concat
      $ Arg.(value & opt_all (list string) [] & info ~docs:s_selection [ "skip" ] ~doc))


  let only_fulminate =
    let doc =
      "With --with-fulminate, instrument only this function (or comma-separated names). \
       Does not select which functions Austen tests."
    in
    Term.(
      const List.concat
      $ Arg.(
          value
          & opt_all (list string) []
          & info ~docs:s_selection [ "only-fulminate" ] ~doc))


  let skip_fulminate =
    let doc =
      "With --with-fulminate, skip instrumentation of this function (or comma-separated \
       names). Does not change Austen's selection."
    in
    Term.(
      const List.concat
      $ Arg.(
          value
          & opt_all (list string) []
          & info ~docs:s_selection [ "skip-fulminate" ] ~doc))


  let dont_run =
    let doc = "Do not run tests, only generate them" in
    Arg.(value & flag & info ~docs:s_output [ "no-run" ] ~doc)


  let gen_max_unfolds =
    let doc =
      "Maximum number of times to inline function calls in symbolic mode (default: 10)"
    in
    Arg.(value & opt (some int) None & info ~docs:s_generation [ "max-unfolds" ] ~doc)


  let sanitize =
    let doc = "Forwarded to the '-fsanitize' argument of the C compiler" in
    Arg.(
      value
      & opt (some string) (fst TestGeneration.default_cfg.sanitizers)
      & info ~docs:s_compilation [ "sanitize" ] ~doc)


  let no_sanitize =
    let doc = "Forwarded to the '-fno-sanitize' argument of the C compiler" in
    Arg.(
      value
      & opt (some string) (snd TestGeneration.default_cfg.sanitizers)
      & info ~docs:s_compilation [ "no-sanitize" ] ~doc)


  let print_seed =
    let doc = "Print seed used by PRNG." in
    Arg.(value & flag & info ~docs:s_generation [ "print-seed" ] ~doc)


  let input_timeout =
    let doc = "Timeout for discarding a generation attempt (ms)" in
    Arg.(
      value
      & opt (some int) TestGeneration.default_cfg.input_timeout
      & info ~docs:s_generation [ "input-timeout" ] ~doc)


  let null_in_every =
    let doc = "Set the likelihood of NULL being generated as 1 in every <n>" in
    Arg.(
      value
      & opt (some int) TestGeneration.default_cfg.null_in_every
      & info ~docs:s_generation [ "null-in-every" ] ~doc)


  let seed =
    let doc = "Set the seed for random testing" in
    let parse value =
      if
        (not (String.equal value ""))
        && String.for_all
             (fun c -> Char.code c >= Char.code '0' && Char.code c <= Char.code '9')
             value
        && Z.numbits (Z.of_string value) <= 64
      then
        Ok value
      else
        Error (`Msg "seed must be an unsigned 64-bit decimal integer")
    in
    let converter = Arg.conv (parse, Format.pp_print_string) in
    Arg.(value & opt (some converter) None & info ~docs:s_generation [ "seed" ] ~doc)


  let logging_level =
    let doc = "Set the logging level for failing inputs from tests" in
    Arg.(
      value
      & opt
          (some (enum TestGeneration.Options.logging_level))
          TestGeneration.default_cfg.logging_level
      & info ~docs:s_logging [ "logging-level" ] ~doc)


  let trace_granularity =
    let doc = "Set the trace granularity for failing inputs from tests" in
    Arg.(
      value
      & opt
          (some (enum TestGeneration.Options.trace_granularity))
          TestGeneration.default_cfg.trace_granularity
      & info ~docs:s_logging [ "trace-granularity" ] ~doc)


  let progress_level =
    let doc = "Set the frequency of progress updates." in
    Arg.(
      value
      & opt
          (some (enum TestGeneration.Options.progress_level))
          TestGeneration.default_cfg.progress_level
      & info ~docs:s_logging [ "progress-level" ] ~doc)


  let until_timeout =
    let doc =
      "Test each selected function for this many seconds (positive; default: 10)"
    in
    Arg.(value & opt (some int) None & info ~docs:s_generation [ "until-timeout" ] ~doc)


  let exit_fast =
    let doc =
      "Stop the campaign at the first failure. Functions after the failing one are not \
       tested"
    in
    Arg.(value & flag & info ~docs:s_generation [ "exit-fast" ] ~doc)


  let coverage ~docs =
    let doc = "(Experimental) Record coverage of tests via [lcov]" in
    Arg.(value & flag & info ~docs [ "coverage" ] ~doc)


  let disable_specialization =
    let doc = "Disable integer specialization in the generator pipeline" in
    Arg.(value & flag & info ~docs:s_generation [ "disable-specialization" ] ~doc)


  let disable_passes =
    let doc = "skip this optimization pass (or comma-separated names)" in
    Arg.(
      value
      & opt
          (list
             (enum
                [ ("reorder", "reorder");
                  ("picks", "picks");
                  ("flatten", "flatten");
                  ("consistency", "consistency");
                  ("lift_constraints", "lift_constraints")
                ]))
          []
      & info ~docs:s_generation [ "disable" ] ~doc)


  let trap =
    let doc = "Raise SIGTRAP on test failure" in
    Arg.(value & flag & info ~docs:s_logging [ "trap" ] ~doc)


  let no_replays =
    let doc = "Disable replaying errors for error messages" in
    Arg.(value & flag & info ~docs:s_logging [ "no-replays" ] ~doc)


  let no_replicas =
    let doc = "Disable synthesizing C code to replicate bugs" in
    Arg.(value & flag & info ~docs:s_logging [ "no-replicas" ] ~doc)


  let output_tyche =
    let doc = "Enable output in Tyche format" in
    Arg.(value & opt (some string) None & info ~docs:s_output [ "output-tyche" ] ~doc)


  let export_spec_json =
    let doc =
      "Dump the specification IR as one JSON file in AustenTest's spec-module format. \
       Every representable function definition is emitted in CN's deterministic \
       definition-discovery order, which defines its one-byte selector ID, even when CN \
       cannot generate tests for it"
    in
    Arg.(
      value
      & opt (some string) TestGeneration.default_cfg.export_spec_json
      & info ~docs:s_output [ "export-spec-json" ] ~docv:"FILE" ~doc)


  let inline =
    let doc =
      "Set inlining mode: 'nothing' (no inlining, default), 'nonrec' (non-recursive \
       only), 'semirec' (non-recursive and semi-recursive), 'rec' (recursive only), or \
       'everything' (both)"
    in
    Arg.(
      value
      & opt (enum TestGeneration.Options.inline_mode) TestGeneration.default_cfg.inline
      & info ~docs:s_generation [ "inline" ] ~doc)


  let experimental_struct_asgn_destruction ~docs =
    let doc = "Destructs struct assignments" in
    Arg.(value & flag & info ~docs [ "experimental-struct-asgn-destruction" ] ~doc)


  let experimental_product_arg_destruction ~docs =
    let doc = "Destructs all records and structs arguments" in
    Arg.(value & flag & info ~docs [ "experimental-product-arg-destruction" ] ~doc)


  let experimental_arg_pruning ~docs =
    let doc = "Enable experimental unused argument pruning optimization" in
    Arg.(value & flag & info ~docs [ "experimental-arg-pruning" ] ~doc)


  let experimental_return_pruning ~docs =
    let doc = "Enable experimental unused return value pruning optimization" in
    Arg.(value & flag & info ~docs [ "experimental-return-pruning" ] ~doc)


  let print_size_info ~docs =
    let doc = "(Experimental) Print size info" in
    Arg.(value & flag & info ~docs [ "print-size-info" ] ~doc)


  let print_backtrack_info ~docs =
    let doc = "(Experimental) Print backtracking info" in
    Arg.(value & flag & info ~docs [ "print-backtrack-info" ] ~doc)


  let print_satisfaction_info ~docs =
    let doc = "(Experimental) Print satisfaction info" in
    Arg.(value & flag & info ~docs [ "print-satisfaction-info" ] ~doc)


  let print_discard_info ~docs =
    let doc = "(Experimental) Print discard info" in
    Arg.(value & flag & info ~docs [ "print-discard-info" ] ~doc)


  let print_timing_info ~docs =
    let doc = "(Experimental) Print timing info" in
    Arg.(value & flag & info ~docs [ "print-timing-info" ] ~doc)


  let progress_backtracks ~docs =
    let doc =
      "(Experimental) Show a running total of backtracks in the test progress line"
    in
    Arg.(value & flag & info ~docs [ "progress-backtracks" ] ~doc)


  let max_input_alloc =
    let doc =
      "Maximum memory size for the random input allocator (default: 32m). Supports \
       suffixes: k/K for kilobytes, m/M for megabytes, g/G for gigabytes. Examples: 32m, \
       33554432, 64m"
    in
    Arg.(
      value
      & opt (some size_converter) None
      & info ~docs:s_generation [ "max-input-alloc" ] ~doc)


  let dsl_log_dir =
    let doc =
      "Write generator DSL intermediate representations to separate stage files in this \
       directory"
    in
    Arg.(
      value
      & opt (some string) None
      & info ~docs:s_logging [ "dsl-log-dir" ] ~docv:"DIR" ~doc)


  let max_stack_depth =
    let doc = "Maximum stack depth for generators" in
    Arg.(
      value
      & opt (some int) TestGeneration.default_cfg.max_stack_depth
      & info ~docs:s_generation [ "max-stack-depth" ] ~doc)


  let max_depth_failures =
    let doc = "Maximum number of depth failures allowed before giving up" in
    Arg.(
      value
      & opt (some int) TestGeneration.default_cfg.max_depth_failures
      & info ~docs:s_generation [ "max-depth-failures" ] ~doc)


  let max_generator_size =
    let doc =
      Printf.sprintf
        "Select each generated test-case size from 1 to this maximum (1 to %d; Austen's \
         default: 100)"
        Austen.max_generator_size_limit
    in
    Arg.(
      value & opt (some int) None & info ~docs:s_generation [ "max-generator-size" ] ~doc)


  let sizing_strategy =
    let doc = "Strategy for deciding test case size." in
    Arg.(
      value
      & opt
          (some (enum TestGeneration.Options.sizing_strategy))
          TestGeneration.default_cfg.sizing_strategy
      & info ~docs:s_generation [ "sizing-strategy" ] ~doc)


  let discard_factor =
    let doc = "Multiplier for maximum allowed discards (default: 10)" in
    Arg.(
      value
      & opt int TestGeneration.default_cfg.discard_factor
      & info ~docs:s_generation [ "discard-factor" ] ~doc)


  let disable_extrema_skew =
    let doc = "Disable extreme value (MIN/MAX) skewing in sized generators" in
    Arg.(value & flag & info ~docs:s_generation [ "disable-extrema-skew" ] ~doc)


  let max_array_length =
    let doc = "Maximum length of arrays generated for `each` quantifiers (default: 50)" in
    Arg.(
      value
      & opt int TestGeneration.default_cfg.max_array_length
      & info ~docs:s_generation [ "max-array-length" ] ~doc)
end

(* Usage checks on the forwarded flags, for Bennet and Darcy. With [--no-run],
   which runs no campaign, the campaign-only flags are rejected, naming the
   first one given; their CLI defaults are unset, so a set value was given
   explicitly. Counts must be in the range Austen accepts. Lucas is unsupported
   whatever its flags, so it is not checked. *)
let validate_invocation (inv : invocation Term.t) : invocation Term.t =
  let check (inv : invocation) =
    let name = TestGeneration.Config.cli_name inv.engine in
    let usage_error msg =
      Printf.eprintf "cn test %s: %s\n" name msg;
      exit Cmd.Exit.cli_error
    in
    (match inv.engine with
     | TestGeneration.Bennet | Darcy ->
       let campaign_only =
         [ ("--until-timeout", Option.is_some inv.until_timeout);
           ("--seed", Option.is_some inv.seed);
           ("--output-tyche", Option.is_some inv.output_tyche);
           ("--exit-fast", inv.exit_fast)
         ]
       in
       (match List.find_opt snd campaign_only with
        | Some (flag, _) when inv.dont_run ->
          usage_error
            (Printf.sprintf
               "%s cannot be used with --no-run, which runs no campaign.\n\
                Try 'cn test %s --help' for more information."
               flag
               name)
        | _ -> ());
       (match inv.until_timeout with
        | Some n when n <= 0 ->
          usage_error "--until-timeout must be a positive number of seconds."
        | _ -> ());
       (match inv.max_generator_size with
        | Some n when n <= 0 || n > Austen.max_generator_size_limit ->
          usage_error
            (Printf.sprintf
               "--max-generator-size must be between 1 and %d."
               Austen.max_generator_size_limit)
        | _ -> ())
     | Lucas -> ());
    inv
  in
  Term.(const check $ inv)


(* Compose two engine flag updaters *)
let compose_flags (a : engine_flags Term.t) (b : engine_flags Term.t)
  : engine_flags Term.t
  =
  Term.(const (fun f g cfg -> g (f cfg)) $ a $ b)


(* Generation flags shared by all engines. They configure the shared test
   harness and generator sizing, which also bound Darcy's path selection:
   the path selectors check the per-test size (from --max-generator-size and
   --sizing-strategy) and stack depth, the harness loop applies
   --discard-factor, and sized skewing (--disable-extrema-skew) is used by
   both the random sized domain and Darcy's default SMT skewing mode.
   --max-generator-size is collected into the [invocation], which forwards it. *)
let gen_term : engine_flags Term.t =
  let make
        max_stack_depth
        max_depth_failures
        sizing_strategy
        discard_factor
        disable_extrema_skew
        max_array_length
        (cfg : TestGeneration.config)
    : TestGeneration.config
    =
    { cfg with
      max_stack_depth;
      max_depth_failures;
      sizing_strategy;
      discard_factor;
      disable_extrema_skew;
      max_array_length
    }
  in
  Term.(
    const make
    $ Flags.max_stack_depth
    $ Flags.max_depth_failures
    $ Flags.sizing_strategy
    $ Flags.discard_factor
    $ Flags.disable_extrema_skew
    $ Flags.max_array_length)


(* The common flag chain, shared by all engine subcommands. [engine] decides
   which engine runs; [engine_flags] is the engine's config updater, so
   wrong-engine flags are rejected as unknown options. The flags [run] uses
   are collected into an [invocation]; until they are forwarded to Austen,
   [$-] parses each other flag but discards its value. Cmdliner evaluates a
   function term before its argument, so [validate_invocation] wraps the
   chain, and it and [run] apply only after every flag has been converted. *)
let mk_term
      ~(engine : TestGeneration.engine Term.t)
      ~(experimental_section : string -> string)
      ~(engine_flags : engine_flags Term.t)
  : unit Term.t
  =
  let open Term in
  let ( $- ) t arg = const (fun x _ -> x) $ t $ arg in
  let invocation =
    let make
          engine
          frontend
          print_steps
          output_dir
          only
          skip
          dont_run
          export_spec_json
          output_tyche
          until_timeout
          seed
          exit_fast
          max_generator_size
          without_ownership_checking
          fulminate
      =
      { engine;
        frontend;
        print_steps;
        output_dir;
        only;
        skip;
        dont_run;
        export_spec_json;
        output_tyche;
        until_timeout;
        seed;
        exit_fast;
        max_generator_size;
        without_ownership_checking;
        fulminate
      }
    in
    const make
    $ engine
    $ Frontend.term
    $ Flags.print_steps
    $ Flags.output_dir
    $ Flags.only
    $ Flags.skip
    $ Flags.dont_run
    $ Flags.export_spec_json
    $ Flags.output_tyche
    $ Flags.until_timeout
    $ Flags.seed
    $ Flags.exit_fast
    $ Flags.max_generator_size
    $ Instrument.Flags.without_ownership_checking
    $ Instrumented.term
        ~docs:s_compilation
        ~experimental_docs:(experimental_section s_compilation)
        ~skip:Flags.skip_fulminate
        ~only:Flags.only_fulminate
  in
  const run
  $ (invocation
     $- Flags.gen_max_unfolds
     $- Term.product Flags.sanitize Flags.no_sanitize
     $- Flags.print_seed
     $- Flags.input_timeout
     $- Flags.null_in_every
     $- Flags.logging_level
     $- Flags.trace_granularity
     $- Flags.progress_level
     $- Flags.coverage ~docs:(experimental_section s_output)
     $- Flags.disable_passes
     $- Flags.trap
     $- Flags.no_replays
     $- Flags.no_replicas
     $- Flags.inline
     $- Flags.experimental_struct_asgn_destruction
          ~docs:(experimental_section s_generation)
     $- Flags.experimental_product_arg_destruction
          ~docs:(experimental_section s_generation)
     $- Flags.experimental_arg_pruning ~docs:(experimental_section s_generation)
     $- Flags.experimental_return_pruning ~docs:(experimental_section s_generation)
     $- Flags.print_size_info ~docs:(experimental_section s_logging)
     $- Flags.print_backtrack_info ~docs:(experimental_section s_logging)
     $- Flags.print_satisfaction_info ~docs:(experimental_section s_logging)
     $- Flags.print_discard_info ~docs:(experimental_section s_logging)
     $- Flags.print_timing_info ~docs:(experimental_section s_logging)
     $- Flags.progress_backtracks ~docs:(experimental_section s_logging)
     $- Flags.max_input_alloc
     $- Flags.dsl_log_dir
     $- Flags.disable_specialization
     $- compose_flags gen_term engine_flags
     |> validate_invocation)


(* Build an engine subcommand. [engine] is named once - both the runtime engine
   constant and its experimental-flag visibility derive from it - and the flags
   are ordered under the shared test-gen sections plus [extra] (e.g. SMT for
   darcy, abstract interpretation for lucas). *)
let mk_cmd
      ~(name : string)
      ~(doc : string)
      ~(extra : string list)
      ~(engine : TestGeneration.engine)
      ~(engine_flags : engine_flags Term.t)
  : unit Cmd.t
  =
  Cmd.v
    (Cmd.info name ~doc ~man:(man_sections ~extra))
    (mk_term
       ~engine:(Term.const engine)
       ~experimental_section:(experimental_docs engine)
       ~engine_flags)
