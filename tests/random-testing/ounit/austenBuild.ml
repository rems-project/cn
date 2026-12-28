(* `cn test bennet|darcy --no-run` against a fake `austen`, which records its
   arguments and exits with a chosen status. Every path that CN passes to
   Austen contains a space. *)

open OUnit2

let fixture () = Sys.getenv "CN_AUSTEN_SCALAR_FIXTURE"

let include_dir () = Filename.dirname (Sys.getenv "CN_AUSTEN_FORCED_INCLUDE")

(* A fresh directory whose path contains a space, removed after [f].
   ([Filename.temp_dir] needs OCaml 5.1; CI builds with 4.14.) *)
let with_temp_dir f =
  let dir = Filename.temp_file "cn austen " "" in
  Sys.remove dir;
  Sys.mkdir dir 0o700;
  let rec remove path =
    match (Unix.lstat path).st_kind with
    | S_DIR ->
      Array.iter (fun name -> remove (Filename.concat path name)) (Sys.readdir path);
      Sys.rmdir path
    | _ -> Sys.remove path
  in
  Fun.protect ~finally:(fun () -> remove dir) (fun () -> f dir)


let read_file path = In_channel.with_open_bin path In_channel.input_all

let write_file path contents =
  Out_channel.with_open_bin path (fun oc -> Out_channel.output_string oc contents)


let copy_file ~src ~dst = write_file dst (read_file src)

(* A fake `austen` in [bin] that writes its NUL-terminated arguments to
   [args], writes [report] (if any) where `--report=` asks, and then dies of
   [signal] or exits with [exit_code]. *)
let install_fake_austen ?report ?signal ?(exit_code = 0) ~bin ~args () =
  let write_report =
    match report with
    | None -> ""
    | Some contents ->
      Printf.sprintf "printf '%%s' %s > \"$report\"\n" (Filename.quote contents)
  in
  let finish =
    match signal with
    | Some signal -> "kill -" ^ signal ^ " $$"
    | None -> "exit " ^ string_of_int exit_code
  in
  let path = Filename.concat bin "austen" in
  write_file
    path
    (Printf.sprintf
       "#!/bin/sh\n\
        report=\n\
        for arg in \"$@\"; do\n\
       \  printf '%%s\\0' \"$arg\"\n\
       \  case \"$arg\" in --report=*) report=${arg#--report=} ;; esac\n\
        done > %s\n\
        %s%s\n"
       (Filename.quote args)
       write_report
       finish);
  Unix.chmod path 0o755


let recorded_args path =
  let recorded = read_file path in
  String.split_on_char '\000' (String.sub recorded 0 (String.length recorded - 1))


let run_cn_test = SpecExport.run_cn_test

let assert_status expected (status, stderr) =
  assert_equal
    ~printer:SpecExport.string_of_process_status
    ~msg:stderr
    (Unix.WEXITED expected)
    status


let assert_contains = SpecExport.assert_contains

(* The fixture copy, the fake Austen's directory and argument recording, and
   the output directory, all below [dir]. *)
type setup =
  { dir : string;
    source : string;
    bin : string;
    args : string;
    out : string
  }

let with_setup ?signal ?exit_code f =
  with_temp_dir
  @@ fun dir ->
  let source = Filename.concat dir "scalar fixture.c" in
  copy_file ~src:(fixture ()) ~dst:source;
  let bin = Filename.concat dir "fake bin" in
  Sys.mkdir bin 0o755;
  let args = Filename.concat dir "austen args" in
  install_fake_austen ?signal ?exit_code ~bin ~args ();
  f { dir; source; bin; args; out = Filename.concat dir "out dir" }


let install_report ?exit_code t json =
  install_fake_austen
    ~report:(Yojson.Safe.to_string json)
    ?exit_code
    ~bin:t.bin
    ~args:t.args
    ()


let source_flags ~source =
  [ source;
    "-D";
    "STEP=1";
    "-I";
    include_dir ();
    "--include";
    Filename.concat (include_dir ()) "forced.h"
  ]


(* `cn test ENGINE` on the fixture, selecting [decrement] unless [select] says
   otherwise, with the fake Austen on [PATH] unless [with_austen] is false. *)
let run
      ?(engine = "bennet")
      ?(select = [ "--only=decrement" ])
      ?(extra = [])
      ?(with_austen = true)
      t
  =
  run_cn_test
    ?path_prefix:(if with_austen then Some t.bin else None)
    ([ engine ]
     @ select
     @ [ "--output-dir"; t.out ]
     @ extra
     @ source_flags ~source:t.source)


let build ?engine ?select ?(extra = []) ?with_austen t =
  run ?engine ?select ~extra:("--no-run" :: extra) ?with_austen t


let report_path t = Filename.concat t.out "report.json"

let default_spec t = Filename.concat t.out "spec.json"

let exported_names = SpecExport.exported_names

(* The arguments that make Austen check ownership and compile the fixture. *)
let source_options () =
  [ "--check-heap-ownership";
    "--cflag=-D";
    "--cflag=__CN_TEST";
    "--cflag=-D";
    "--cflag=__AUSTEN_TEST";
    "--cflag=-D";
    "--cflag=STEP=1";
    "--cflag=-I";
    "--cflag=" ^ include_dir ();
    "--cflag=-include";
    "--cflag=" ^ Filename.concat (include_dir ()) "forced.h";
    "--cflag=-D";
    "--cflag=DEBUG";
    "--cflag=-D";
    "--cflag=CN_MODE"
  ]


(* The arguments CN passes to Austen to build [fn] from [target], by default the
   fixture itself. *)
let expected_argv
      ?max_generator_size
      ?(engine = "bennet")
      ?(fn = "decrement")
      ?(options = source_options ())
      ?target
      t
  =
  [ "test";
    "--engine=" ^ engine;
    "--function=" ^ fn;
    "--work=" ^ Filename.concat t.out "work";
    "--build-only"
  ]
  @ (match max_generator_size with
     | Some size -> [ "--max-generator-size=" ^ string_of_int size ]
     | None -> [])
  @ options
  @ [ "--"; default_spec t; Option.value target ~default:t.source ]


let assert_build_arguments ?max_generator_size ?engine ?fn ?options ?target t =
  assert_equal
    ~printer:(String.concat "\n")
    (expected_argv ?max_generator_size ?engine ?fn ?options ?target t)
    (recorded_args t.args)


let assert_no_build t =
  assert_bool "the output directory was created" (not (Sys.file_exists t.out));
  assert_bool "the fake Austen ran" (not (Sys.file_exists t.args))


(* [--max-generator-size] is not campaign-only: a build receives it too. *)
let builds ?(engine = "bennet") ?max_generator_size () _ =
  with_setup
  @@ fun t ->
  let extra =
    match max_generator_size with
    | Some size -> [ "--max-generator-size=" ^ string_of_int size ]
    | None -> []
  in
  build ~engine ~extra t |> assert_status 0;
  assert_build_arguments ?max_generator_size ~engine t;
  assert_bool "the specification was not exported" (Sys.file_exists (default_spec t))


let fulminate_build _ =
  with_setup
  @@ fun t ->
  write_file
    t.source
    ("#ifndef __CN_INSTRUMENT\n#error missing instrumentation macro\n#endif\n"
     ^ read_file t.source
     ^ "\nint main(void) { return 0; }\n");
  build
    ~engine:"darcy"
    ~extra:
      [ "--with-fulminate";
        "--only-fulminate=decrement";
        "--source-locs-mode";
        "--max-bump-blocks=4";
        "--bump-block-size=32k";
        "--without-ownership-checking"
      ]
    t
  |> assert_status 0;
  let target = Filename.concat t.out "scalar fixture.exec.o" in
  assert_bool "missing instrumented object" (Sys.file_exists target);
  assert_build_arguments ~engine:"darcy" ~options:[] ~target t;
  let c = read_file (Filename.concat t.out "scalar fixture.exec.c") in
  List.iter
    (fun needle -> assert_contains ~needle c)
    [ "void austen_before_each(void)";
      ".max_bump_blocks = 4";
      ".bump_block_size = 32768";
      "static_scalarfixture_twice";
      "scalar fixture.c:"
    ];
  assert_bool
    "line markers would attribute generated lines to the original source"
    (not (String.split_on_char '\n' c |> List.exists (String.starts_with ~prefix:"# ")));
  assert_equal
    [ "increment"; "decrement"; "twice"; "main" ]
    (exported_names "functions" (Yojson.Safe.from_file (default_spec t)))


(* A Fulminate dump would include its memory pool. Other targets keep the
   caller's filter. *)
let fulminate_excludes_memory_from_core_dumps _ =
  let path = "/proc/self/coredump_filter" in
  skip_if (not (Sys.file_exists path)) "needs Linux's core dump filter";
  let filter_with extra =
    with_setup
    @@ fun t ->
    let recorded = Filename.concat t.dir "filter" in
    write_file
      (Filename.concat t.bin "austen")
      (Printf.sprintf "#!/bin/sh\ncat %s > %s\n" path (Filename.quote recorded));
    build ~extra t |> assert_status 0;
    String.trim (read_file recorded)
  in
  assert_equal ~printer:Fun.id (String.trim (read_file path)) (filter_with []);
  assert_equal ~printer:Fun.id "00000000" (filter_with [ "--with-fulminate" ])


let fulminate_output_conflict _ =
  with_setup
  @@ fun t ->
  let path = Filename.concat t.out "scalar fixture.exec.c" in
  build ~extra:[ "--with-fulminate"; "--export-spec-json"; path ] t |> assert_status 2;
  assert_no_build t


let flexible_array_layouts_are_isolated _ =
  with_setup
  @@ fun t ->
  write_file
    t.source
    ("struct packet { int count; int data[]; };\n\
      struct link { struct packet *packet; };\n\
      struct chain { struct link *link; };\n\
      struct fixed { int count; };\n"
     ^ read_file t.source);
  build t |> assert_status 0;
  let exported = Yojson.Safe.from_file (default_spec t) in
  assert_equal [ "increment"; "decrement"; "twice" ] (exported_names "functions" exported);
  let types = exported_names "types" exported in
  assert_bool "the supported fixed layout was dropped" (List.mem "fixed" types);
  List.iter
    (fun name ->
       assert_bool
         ("an unsupported layout was exported: " ^ name)
         (not (List.mem name types)))
    [ "packet"; "link"; "chain" ]


(* A specification path that names the source, directly, through a link or
   as another name of the same file, is refused before anything is written. *)
let spec_cannot_replace_source _ =
  with_setup
  @@ fun t ->
  let original = read_file t.source in
  let symlink = Filename.concat t.dir "linked spec.json" in
  let hard_link = Filename.concat t.dir "second name.json" in
  Unix.symlink t.source symlink;
  Unix.link t.source hard_link;
  List.iter
    (fun path ->
       let status, stderr = build ~extra:[ "--export-spec-json"; path ] t in
       assert_status 2 (status, stderr);
       assert_contains ~needle:"refusing to overwrite it" stderr;
       assert_equal
         ~msg:("the source was changed through " ^ path)
         original
         (read_file t.source);
       assert_bool "Austen ran" (not (Sys.file_exists t.args)))
    [ t.source; symlink; hard_link ]


let selection_preserves_the_complete_export _ =
  with_setup
  @@ fun t ->
  write_file
    t.source
    ("static int helper(void) { return 0; }\n"
     ^ read_file t.source
     ^ "\nint main(void) { return helper(); }\n");
  let complete_spec = Filename.concat t.dir "complete module.json" in
  run_cn_test ([ "export"; "-o"; complete_spec ] @ source_flags ~source:t.source)
  |> assert_status 0;
  let complete_export = read_file complete_spec in
  (* Selector positions follow from this order, which every selection below
     must reproduce byte for byte. *)
  assert_equal
    ~printer:(String.concat ", ")
    [ "helper"; "increment"; "decrement"; "twice"; "main" ]
    (exported_names "functions" (Yojson.Safe.from_string complete_export));
  List.iteri
    (fun index (select, fn) ->
       let t = { t with out = t.out ^ string_of_int index } in
       build ~select t |> assert_status 0;
       assert_equal
         ~msg:"testing selection changed the complete exported module"
         complete_export
         (read_file (default_spec t));
       assert_build_arguments ~fn t)
    [ ([ "--only=decrement" ], "decrement");
      ([ "--skip=increment,twice" ], "decrement");
      ( [ "--only=twice,decrement,increment";
          "--only=decrement";
          "--skip=increment";
          "--skip=twice"
        ],
        "decrement" );
      ([ "--only=twice,increment"; "--skip=increment" ], "twice")
    ];
  Sys.remove t.args;
  List.iter
    (fun fn ->
       let t = { t with out = t.out ^ " nonroot " ^ fn } in
       let ((_, stderr) as result) = build ~select:[ "--only=" ^ fn ] t in
       assert_status 2 result;
       assert_contains ~needle:("functions specified in --only not found: " ^ fn) stderr;
       assert_no_build t)
    [ "helper"; "main" ]


let unexportable_selected_root_is_refused_before_output _ =
  with_setup
  @@ fun t ->
  copy_file ~src:(Sys.getenv "CN_UNINIT_VALUE_FIXTURE") ~dst:t.source;
  let ((_, stderr) as result) = run ~select:[ "--only=reads_uninitialized" ] t in
  assert_status 2 result;
  assert_contains
    ~needle:"selected function reads_uninitialized could not be exported"
    stderr;
  assert_no_build t


let missing_austen_is_reported _ =
  with_setup
  @@ fun t ->
  let ((_, stderr) as result) = build ~with_austen:false t in
  assert_status 2 result;
  assert_contains ~needle:"could not find 'austen' on PATH" stderr;
  assert_contains
    ~needle:"cargo install austen --git https://github.com/ZippeyKeys12/austen --rev"
    stderr;
  assert_no_build t


let child_status ?signal ?exit_code ?(needle = "") expected _ =
  with_setup ?signal ?exit_code
  @@ fun t ->
  let ((_, stderr) as result) = build t in
  assert_status expected result;
  assert_bool "the fake Austen did not run" (Sys.file_exists t.args);
  assert_contains ~needle stderr


let unspawnable_austen_is_reported _ =
  with_setup
  @@ fun t ->
  (* Executable and discoverable, but its interpreter is absent. *)
  write_file (Filename.concat t.bin "austen") "#!/cn-test-nonexistent-interpreter\n";
  let ((_, stderr) as result) = build t in
  assert_status 2 result;
  assert_contains ~needle:"could not run '" stderr;
  assert_bool "the fake Austen ran" (not (Sys.file_exists t.args))


let invalid_selection_is_refused ~message select _ =
  with_setup
  @@ fun t ->
  let ((_, stderr) as result) = build ~select t in
  assert_status 2 result;
  assert_contains ~needle:message stderr;
  assert_no_build t


let campaign_option_with_no_run_is_refused (flag, value) _ =
  with_setup
  @@ fun t ->
  (* Invalid C proves option validation happens before the frontend. *)
  write_file t.source "#error frontend must not run\n";
  let ((_, stderr) as result) = run ~extra:([ "--no-run"; flag ] @ value) t in
  assert_status 124 result;
  assert_contains ~needle:(flag ^ " cannot be used with --no-run") stderr;
  assert_no_build t


let suite =
  "austen build-only"
  >::: [ "builds one function with bennet" >:: builds ();
         "builds one function with darcy" >:: builds ~engine:"darcy" ();
         "builds with --max-generator-size" >:: builds ~max_generator_size:32 ();
         "compiles Fulminate before the Austen build" >:: fulminate_build;
         "excludes memory from core dumps only with Fulminate"
         >:: fulminate_excludes_memory_from_core_dumps;
         "protects the specification from Fulminate output" >:: fulminate_output_conflict;
         "builds a scalar root beside flexible array layouts"
         >:: flexible_array_layouts_are_isolated;
         "refuses a specification path that is the source" >:: spec_cannot_replace_source;
         "selection preserves the complete export"
         >:: selection_preserves_the_complete_export;
         "refuses an unexportable selected root before creating output"
         >:: unexportable_selected_root_is_refused_before_output;
         "reports a missing austen" >:: missing_austen_is_reported;
         "reports an austen failure"
         >:: child_status
               ~exit_code:1
               ~needle:"exited with status 1 while building the harness for decrement"
               2;
         "preserves an austen interruption" >:: child_status ~exit_code:130 130;
         "reports a signaled austen"
         >:: child_status ~signal:"TERM" ~needle:"was killed by SIGTERM" 2;
         "reports an unspawnable austen" >:: unspawnable_austen_is_reported;
         "refuses an unmatched --only"
         >:: invalid_selection_is_refused
               ~message:"functions specified in --only not found: absent"
               [ "--only=absent" ];
         "refuses a selection emptied by --skip"
         >:: invalid_selection_is_refused
               ~message:"no functions were selected for testing"
               [ "--only=decrement"; "--skip=decrement" ]
       ]
       @ List.map
           (fun ((flag, _) as option) ->
              flag ^ " with --no-run" >:: campaign_option_with_no_run_is_refused option)
           [ ("--until-timeout", [ "0" ]);
             ("--seed", [ "0" ]);
             ("--output-tyche", [ "tyche.jsonl" ]);
             ("--exit-fast", [])
           ]
