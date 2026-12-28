(* Fulminate operates on the frontend's preprocessed file. Austen accepts a
   single target, so partially link the instrumented file and its runtime
   into one relocatable object. Reapplying the user's -include/-D arguments
   here would preprocess the source a second time. *)
open Cn

type options =
  { skip_and_only : string list * string list;
    source_locs_mode : bool;
    correct_missing_ownership_mode : bool;
    remove_uninterp : bool;
    experimental_ownership_stack_mode : bool;
    max_bump_blocks : int option;
    bump_block_size : int option
  }

let term ~docs ~experimental_docs ~skip ~only =
  let open Cmdliner in
  let with_fulminate =
    let doc =
      "Run Fulminate on the source before testing. Check C memory accesses, inline \
       assertions and nested function contracts during each test."
    in
    Arg.(value & flag & info ~docs [ "with-fulminate" ] ~doc)
  in
  let make
        enabled
        skip_and_only
        source_locs_mode
        correct_missing_ownership_mode
        remove_uninterp
        experimental_ownership_stack_mode
        max_bump_blocks
        bump_block_size
    =
    if enabled then
      Some
        { skip_and_only;
          source_locs_mode;
          correct_missing_ownership_mode;
          remove_uninterp;
          experimental_ownership_stack_mode;
          max_bump_blocks;
          bump_block_size
        }
    else
      None
  in
  Term.(
    const make
    $ with_fulminate
    $ product skip only
    $ Instrument.Flags.source_locs_mode
    $ Instrument.Flags.correct_missing_ownership_mode
    $ Instrument.Flags.remove_uninterp
    $ Instrument.Flags.experimental_ownership_stack_mode ~docs:experimental_docs
    $ Instrument.Flags.max_bump_blocks
    $ Instrument.Flags.bump_block_size)


(* Defined for the frontend run whose output Fulminate instruments. *)
let macros = [ ("__CN_INSTRUMENT", None) ]

let preprocessed_file () =
  let path = Filename.temp_file "cn_test_" ".c" in
  (* The frontend may exit before Fulminate gets to consume and remove it. *)
  at_exit (fun () -> try Unix.unlink path with Unix.Unix_error (ENOENT, _, _) -> ());
  path


(* Cerberus has already recorded the source locations. A marker left in
   the generated file would attribute injected lines to the original file.
   Preserve line numbers for Fulminate's raw injection positions. *)
let blank_linemarkers file =
  let contents = In_channel.with_open_bin file In_channel.input_all in
  let marker = Str.regexp {|^# [0-9]+ ".*"[ 0-9]*$|} in
  Out_channel.with_open_bin file (fun oc ->
    Out_channel.output_string oc (Str.global_replace marker "" contents))


let paths dir source =
  let c = Filename.concat dir (Fulminate.get_instrumented_filename source) in
  (c, Filename.remove_extension c ^ ".o")


(* In a Dune build use the runtime built alongside the executable. An
   installed cn finds the same files under its installation prefix. *)
let runtime () =
  let prefix = Filename.dirname (Filename.dirname (Unix.realpath Sys.executable_name)) in
  let installed = Filename.concat prefix "lib/cn/runtime" in
  let obj = "libcn_austen.o" in
  let local = Filename.concat prefix ("runtime/austen/" ^ obj) in
  if Sys.file_exists local then
    (Filename.concat prefix "runtime/libcn/include", local)
  else
    (Filename.concat installed "include", Filename.concat installed obj)


(* What Austen needs beyond Fulminate's output: the hook it runs before each
   input, and an external name for each static function in the exported module,
   including those that are not instrumented. The hook passes Fulminate's
   configuration to the adapter in runtime/austen/austen.c. *)
let append_harness_support ~source ~prog5 (opts : options) c =
  let config =
    Printf.sprintf
      "(struct fulm_init_config){.max_bump_blocks = %d, .bump_block_size = %d, .flags = \
       {.with_ghost_args = 1, .source_locs_mode = %d, .correct_missing_ownership = %d, \
       .ownership_stack_mode = %d}}"
      (Option.value opts.max_bump_blocks ~default:0)
      (Option.value opts.bump_block_size ~default:0)
      (* The ownership stack mode requires source locations. *)
      (Bool.to_int (opts.source_locs_mode || opts.experimental_ownership_stack_mode))
      (Bool.to_int opts.correct_missing_ownership_mode)
      (Bool.to_int opts.experimental_ownership_stack_mode)
  in
  let aliases =
    Fulminate.Extract.collect_instrumentation prog5
    |> fst
    |> List.filter_map (fun (inst : Fulminate.Extract.instrumentation) ->
      if inst.is_static then (
        let fn = Sym.pp_string inst.fn in
        Some
          (Printf.sprintf
             "extern __typeof__(%s) %s __attribute__((alias(\"%s\")));\n"
             fn
             (TestGeneration.static_name source inst.fn)
             fn))
      else
        None)
  in
  Out_channel.with_open_gen [ Open_append; Open_binary ] 0o666 c (fun oc ->
    Printf.fprintf
      oc
      "\n\
       /* AUSTEN HARNESS SUPPORT */\n\
       void cn_austen_before_each(struct fulm_init_config);\n\
       void austen_before_each(void)\n\
       {\n\
      \  cn_austen_before_each(%s);\n\
       }\n\
       %s"
      config
      (String.concat "" aliases))


(* Fulminate reserves a pool of about 2 GiB. Linux pipes a core dump to a crash
   handler regardless of the core size limit, and Austen drops a crash that then
   takes too long. Exclude all memory from the dumps of this process's children,
   which inherit the filter. Systems without the filter need no change. *)
let exclude_memory_from_core_dumps () =
  try
    Out_channel.with_open_gen [ Open_wronly ] 0 "/proc/self/coredump_filter" (fun oc ->
      Out_channel.output_string oc "0")
  with
  | Sys_error _ -> ()


let prepare
      ~print_steps
      ~source
      ~cc
      ~output_dir
      ~without_ownership_checking
      ~cerb_conf
      ~ail_prog
      ~prog5
      (opts : options)
      pp_file
  =
  let c, target = paths output_dir source in
  let include_dir, runtime_object = runtime () in
  if not (Sys.file_exists runtime_object) then
    failwith ("cannot find the Fulminate runtime at " ^ runtime_object);
  blank_linemarkers pp_file;
  (* Leave [with_testing] off: it would delete main, which Austen links, and wrap
     only the instrumented static functions. *)
  Cerb_colour.without_colour
    (fun () ->
       Fulminate.main
         ~cerb_conf
         ~without_ownership_checking
         ~without_loop_invariants:true
         ~with_loop_leak_checks:false
         ~without_lemma_checks:false
         ~without_inline_statements:false
         ~source_locs_mode:opts.source_locs_mode
         ~correct_missing_ownership_mode:opts.correct_missing_ownership_mode
         ~accept_uninterp:false
         ~remove_uninterp:opts.remove_uninterp
         ~experimental_ownership_stack_mode:opts.experimental_ownership_stack_mode
         ~keep_tag_definitions:false
         ~with_testing:false
         ~skip_and_only:opts.skip_and_only
         ~disable_ghost_arg_failure:true
         ?max_bump_blocks:opts.max_bump_blocks
         ?bump_block_size:opts.bump_block_size
         source
         cc
         pp_file
         (Filename.basename c)
         output_dir
         ail_prog
         prog5;
       append_harness_support ~source ~prog5 opts c)
    ();
  (* Match Austen's coverage build when Clang is available. The campaign
     and the coverage evaluator share the object, so include the PC table. *)
  let compiler, coverage =
    match Austen.find_executable ~name:"clang" () with
    | Some path ->
      ( path,
        [ "-fsanitize-coverage=trace-pc-guard,pc-table";
          "-fno-sanitize-link-runtime";
          "-Wno-implicitly-unsigned-literal"
        ] )
    | None -> (cc, [])
  in
  let args =
    coverage
    @ [ "-std=gnu11";
        "-fdata-sections";
        "-fno-common";
        "-I";
        include_dir;
        "-r";
        "-nostdlib";
        "-o";
        target;
        Unix.realpath c;
        runtime_object
      ]
  in
  if print_steps then print_endline ("Running: " ^ Filename.quote_command compiler args);
  match Austen.run (compiler :: args) with
  | Ok (Unix.WEXITED 0) -> target
  | Ok (Unix.WEXITED 130) -> exit 130
  | Ok status -> failwith ("compiling Fulminate target: " ^ Austen.string_of_status status)
  | Error msg -> failwith ("could not run " ^ compiler ^ ": " ^ msg)
