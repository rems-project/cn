open OUnit2
module AT = Cn.ArgumentTypes
module Export = Cn.TestGeneration.Private.SpecExport
module Sym = Cn.Sym

let referenced_symbol_is_found _ =
  let target = Sym.fresh "target" in
  let other = Sym.fresh "other" in
  let json =
    `Assoc
      [ ( "outer",
          `List
            [ Export.json_of_sym other; `Assoc [ ("term", Export.json_of_sym target) ] ]
        )
      ]
  in
  assert_bool
    "nested target symbol should be found"
    (Export.json_mentions_sym target json);
  assert_bool
    "different symbol should not match"
    (not (Export.json_mentions_sym (Sym.fresh "absent") json))


let qualifiers_match_austen_serde _ =
  let qualifiers : Cn.Sctypes.Qualifiers.t =
    { const = false; restrict = true; volatile = false }
  in
  assert_equal
    ~printer:Yojson.Safe.to_string
    (`Assoc
        [ ("const_", `Bool false); ("restrict", `Bool true); ("volatile", `Bool false) ])
    (Export.json_of_quals qualifiers)


let exact_storage_types_match_austen_serde _ =
  let open Cn.Sctypes in
  assert_equal
    ~printer:Yojson.Safe.to_string
    (`Assoc
        [ ( "Array",
            `List
              [ `Assoc [ ("Integer", `Assoc [ ("Unsigned", `String "LongLong") ]) ];
                `Int 3
              ] )
        ])
    (Export.json_of_sct (Array (Integer (Unsigned LongLong), Some 3)))


let linkage_and_owner_selection_are_deterministic _ =
  assert_equal
    ~printer:Yojson.Safe.to_string
    (`Assoc [ ("kind", `String "external") ])
    (Export.json_of_global_linkage ~is_external:true ~owner:None ~c_name:"shared");
  assert_equal
    ~printer:Yojson.Safe.to_string
    (`Assoc [ ("kind", `String "internal"); ("owner", `String "first") ])
    (Export.json_of_global_linkage
       ~is_external:false
       ~owner:(Some "first")
       ~c_name:"local");
  assert_equal
    (Some "first")
    (Export.first_non_static_owner
       [ (true, "static_one"); (false, "first"); (false, "second") ]);
  assert_raises
    (Export.Unrepresentable
       "internal global local has no exported non-static owner function")
    (fun () ->
       ignore
         (Export.json_of_global_linkage ~is_external:false ~owner:None ~c_name:"local"))


let unsupported_storage_objects_are_refused _ =
  let open Cn.Sctypes in
  let no_tag _ = None in
  List.iter
    (fun (ct, reason) ->
       assert_raises (Export.Unrepresentable reason) (fun () ->
         Export.validate_global_type_with no_tag ct))
    [ (Void, "a void global");
      (Array (Integer (Signed Int_), None), "an incomplete global array");
      (Array (Integer (Signed Int_), Some 0), "a zero-sized global array")
    ]


let string_of_process_status = function
  | Unix.WEXITED code -> "exited " ^ string_of_int code
  | Unix.WSIGNALED signal -> "signaled " ^ string_of_int signal
  | Unix.WSTOPPED signal -> "stopped " ^ string_of_int signal


(* The environment with every `PATH` entry that provides `austen` removed, so
   the export is shown not to depend on Austen being installed, and with
   [path_prefix] (if any) put first on `PATH`. *)
let environment_without_austen ?path_prefix () =
  let without_austen path =
    String.split_on_char ':' path
    |> List.filter (fun dir ->
      (not (String.equal dir "")) && not (Sys.file_exists (Filename.concat dir "austen")))
    |> String.concat ":"
  in
  let prefix = "PATH=" in
  Array.map
    (fun binding ->
       let n = String.length prefix in
       if String.starts_with ~prefix binding then
         prefix
         ^ Option.fold ~none:"" ~some:(fun dir -> dir ^ ":") path_prefix
         ^ without_austen (String.sub binding n (String.length binding - n))
       else
         binding)
    (Unix.environment ())


(* Run `cn ARGS` in [env] (by default, without Austen) and wait for it. *)
let run_cn ?env ?(stdout_fd = Unix.stdout) ?(stderr_fd = Unix.stderr) args =
  let cn = Sys.getenv "CN_TEST_EXE" in
  let env = match env with Some env -> env | None -> environment_without_austen () in
  let pid =
    Unix.create_process_env
      cn
      (Array.of_list (cn :: args))
      env
      Unix.stdin
      stdout_fd
      stderr_fd
  in
  let _, status = Unix.waitpid [] pid in
  status


let run_cn_test_export ?stdout_fd ?stderr_fd args =
  run_cn ?stdout_fd ?stderr_fd ("test" :: "export" :: args)


let with_null_fd f =
  let null_fd = Unix.openfile Filename.null [ Unix.O_WRONLY ] 0 in
  Fun.protect ~finally:(fun () -> Unix.close null_fd) (fun () -> f null_fd)


(* Run `cn test ARGS` with [path_prefix] (if any) before a [PATH] that
   provides no other `austen`, returning its status and standard error. *)
let run_cn_test ?path_prefix args =
  let stderr_path = Filename.temp_file "cn-test-stderr" ".txt" in
  Fun.protect
    ~finally:(fun () -> Sys.remove stderr_path)
    (fun () ->
       let status =
         with_null_fd (fun null_fd ->
           let err_fd = Unix.openfile stderr_path [ O_WRONLY; O_TRUNC ] 0 in
           Fun.protect
             ~finally:(fun () -> Unix.close err_fd)
             (fun () ->
                run_cn
                  ~env:(environment_without_austen ?path_prefix ())
                  ~stdout_fd:null_fd
                  ~stderr_fd:err_fd
                  ("test" :: args)))
       in
       (status, In_channel.with_open_bin stderr_path In_channel.input_all))


let run_export_process ?stdout_fd ?stderr_fd fixture_env path =
  run_cn_test_export ?stdout_fd ?stderr_fd [ Sys.getenv fixture_env; "-o"; path ]


let run_export fixture_env =
  let path = Filename.temp_file "cn-spec-export" ".json" in
  Sys.remove path;
  let cleanup () = if Sys.file_exists path then Sys.remove path in
  Fun.protect ~finally:cleanup (fun () ->
    let status = run_export_process fixture_env path in
    assert_equal ~printer:string_of_process_status (Unix.WEXITED 0) status;
    assert_bool "the exporter did not write its JSON file" (Sys.file_exists path);
    Yojson.Safe.from_file path)


let json_field name = function
  | `Assoc fields -> List.assoc name fields
  | json -> assert_failure ("expected an object, got " ^ Yojson.Safe.to_string json)


let exported_functions fixture_env =
  match json_field "functions" (run_export fixture_env) with
  | `List functions -> functions
  | json ->
    assert_failure ("expected exported functions, got " ^ Yojson.Safe.to_string json)


let one_exported_function fixture_env =
  match exported_functions fixture_env with
  | [ fn ] -> fn
  | functions ->
    assert_failure
      ("expected exactly one exported function, got "
       ^ Yojson.Safe.to_string (`List functions))


let assert_integer_ctype json = assert_equal (`String "int") (json_field "kind" json)

let enum_argument_function_is_exported _ =
  let fn = one_exported_function "CN_ENUM_ARGUMENT_FIXTURE" in
  assert_equal (`String "identity") (json_field "name" fn);
  (match json_field "params" fn with
   | `List [ param ] -> assert_integer_ctype (json_field "type" param)
   | json ->
     assert_failure ("expected one exported parameter, got " ^ Yojson.Safe.to_string json));
  assert_integer_ctype (json_field "return" fn)


let enum_return_function_is_exported _ =
  let fn = one_exported_function "CN_ENUM_RETURN_FIXTURE" in
  assert_equal (`String "identity") (json_field "name" fn);
  assert_equal (`List []) (json_field "params" fn);
  assert_integer_ctype (json_field "return" fn)


let untestable_functions_join_testable_ones _ =
  let functions = exported_functions "CN_MIXED_EXPORT_FIXTURE" in
  let names = List.map (fun fn -> json_field "name" fn) functions in
  assert_equal
    [ `String "helper"; `String "specified"; `String "identity"; `String "main" ]
    names;
  let helper = List.hd functions in
  assert_equal
    ~printer:Yojson.Safe.to_string
    (`String "internal")
    (json_field "linkage" helper);
  let main = List.nth functions 3 in
  assert_equal
    ~printer:Yojson.Safe.to_string
    (`String "external")
    (json_field "linkage" main)


let output_path_is_required _ =
  with_null_fd
  @@ fun null_fd ->
  let status =
    run_cn_test_export
      ~stdout_fd:null_fd
      ~stderr_fd:null_fd
      [ Sys.getenv "CN_MIXED_EXPORT_FIXTURE" ]
  in
  assert_equal ~printer:string_of_process_status (Unix.WEXITED 124) status


let json_list = function
  | `List items -> items
  | json -> assert_failure ("expected a list, got " ^ Yojson.Safe.to_string json)


let rec json_nodes json =
  json
  ::
  (match json with
   | `Assoc fields -> List.concat_map (fun (_, value) -> json_nodes value) fields
   | `List items -> List.concat_map json_nodes items
   | _ -> [])


let has_variant name = function
  | `Assoc [ (tag, _) ] -> String.equal name tag
  | _ -> false


(* The name of an exported item: a string, or a symbol record holding one. *)
let export_name item =
  match json_field "name" item with
  | `String name -> Some name
  | `Assoc fields ->
    (match List.assoc_opt "name" fields with
     | Some (`String name) -> Some name
     | _ -> None)
  | _ -> None


let exported_names kind exported =
  json_field kind exported
  |> json_list
  |> List.map (fun item -> Option.value ~default:"" (export_name item))


let named_export kind name exported =
  json_field kind exported
  |> json_list
  |> List.find (fun item -> Option.equal String.equal (export_name item) (Some name))


let bits sign width = `Assoc [ ("Bits", `List [ `String sign; `Int width ]) ]

let computational_binding fn =
  match json_field "internal" fn with
  | `Assoc [ ("Computational", `List [ `List [ symbol; bt ]; _ ]) ] -> (symbol, bt)
  | json ->
    assert_failure ("expected a computational argument, got " ^ Yojson.Safe.to_string json)


let integer_const sign limbs =
  `Assoc
    [ ("term", `Assoc [ ("Const", `Assoc [ ("Z", `List [ `Int sign; `List limbs ]) ]) ]);
      ("bt", `String "Integer")
    ]


(* The integer view of a Bool [condition]: exactly [ite(condition, 1, 0)]. *)
let is_boolean_view condition = function
  | `Assoc [ ("term", `Assoc [ ("Ite", `List [ operand; one; zero ]) ]); ("bt", bt) ]
  | `Assoc [ ("bt", bt); ("term", `Assoc [ ("Ite", `List [ operand; one; zero ]) ]) ] ->
    Yojson.Safe.equal bt (`String "Integer")
    && Yojson.Safe.equal (json_field "bt" operand) (`String "Bool")
    && condition (json_field "term" operand)
    && Yojson.Safe.equal one (integer_const 1 [ `Int 1 ])
    && Yojson.Safe.equal zero (integer_const 0 [])
  | _ -> false


let integer_alias (raw, raw_bt) chain =
  List.find_map
    (function
      | `Assoc [ ("Define", `List [ `List [ symbol; value ]; _ ]) ] ->
        let is_raw term = Yojson.Safe.equal term (`Assoc [ ("Sym", raw) ]) in
        (match (raw_bt, json_field "term" value) with
         | `String "Bool", _ when is_boolean_view is_raw value -> Some symbol
         | ( `Assoc [ ("Bits", _) ],
             `Assoc [ ("Cast", `List [ `String "Integer"; operand ]) ] )
           when Yojson.Safe.equal (json_field "bt" operand) raw_bt
                && is_raw (json_field "term" operand) ->
           Some symbol
         | _ -> None)
      | _ -> None)
    (json_nodes chain)


(* Every widths test only inspects the export, so run it once. *)
let widths_export = lazy (run_export "CN_EXPORT_WIDTHS_FIXTURE")

let scalar_boundaries_keep_integer_logic _ =
  let exported = Lazy.force widths_export in
  List.iter
    (fun (name, expected) ->
       let fn = named_export "functions" name exported in
       let raw, actual = computational_binding fn in
       assert_equal ~msg:name ~printer:Yojson.Safe.to_string expected actual;
       let logical =
         match integer_alias (raw, actual) (json_field "internal" fn) with
         | Some symbol -> symbol
         | None -> assert_failure (name ^ " has no integer alias of its raw argument")
       in
       assert_bool
         "the raw and logical binders must be distinct"
         (not (Yojson.Safe.equal raw logical));
       assert_bool
         "the original logical argument must remain available to the postcondition"
         (List.mem (`Assoc [ ("Sym", logical) ]) (json_nodes (json_field "ensures" fn)));
       List.iter
         (function
           | `Assoc fields
             when Option.equal
                    Yojson.Safe.equal
                    (List.assoc_opt "term" fields)
                    (Some (`Assoc [ ("Sym", raw) ])) ->
             assert_equal
               ~msg:"every raw-symbol occurrence must retain its finite-width type"
               ~printer:Yojson.Safe.to_string
               expected
               (List.assoc "bt" fields)
           | _ -> ())
         (json_nodes fn))
    [ ("signed_echo", bits "Signed" 8);
      ("unsigned_echo", bits "Unsigned" 64);
      ("boolean_echo", `String "Bool")
    ];
  let boolean = named_export "functions" "boolean_echo" exported in
  let ensures = json_field "ensures" boolean in
  (match json_field "var" ensures with
   | `List [ raw; `String "Bool" ] ->
     assert_bool
       "the Boolean return must be converted to an integer with return ? 1 : 0"
       (Option.is_some (integer_alias (raw, `String "Bool") (json_field "body" ensures)))
   | _ -> assert_failure "Austen requires a Bool return binder");
  let internal = json_field "internal" boolean in
  let logical = Option.get (integer_alias (computational_binding boolean) internal) in
  let logical_term =
    `Assoc [ ("term", `Assoc [ ("Sym", logical) ]); ("bt", `String "Integer") ]
  in
  let le left right = `Assoc [ ("Binop", `List [ `String "Le"; left; right ]) ] in
  assert_bool
    "C Boolean inputs must remain restricted to zero or one"
    (List.mem (le (integer_const 0 []) logical_term) (json_nodes internal)
     && List.mem (le logical_term (integer_const 1 [ `Int 1 ])) (json_nodes internal))


let owned_boundaries_keep_predicate_values_integer _ =
  let exported = Lazy.force widths_export in
  let predicate = named_export "predicates" "WidthCell" exported in
  assert_equal (`String "Integer") (json_field "oarg" predicate);
  let used_values =
    `List [ predicate; named_export "functions" "owned_increment" exported ]
  in
  let bindings =
    List.filter_map
      (function
        | `Assoc
            [ ( "Resource",
                `List
                  [ `List [ symbol; `List [ `Assoc [ ("P", `Assoc request) ]; bt ] ];
                    rest
                  ] )
            ] ->
          (match List.assoc "name" request with
           | `Assoc
               [ ( "Owned",
                   `List
                     [ `Assoc [ ("Integer", `Assoc [ ("Signed", `String "Int") ]) ];
                       init
                     ] )
               ] ->
             Some (symbol, bt, init, rest)
           | _ -> None)
        | _ -> None)
      (json_nodes used_values)
  in
  assert_bool
    "the regression must exercise scalar owned storage"
    (List.length bindings > 0);
  List.iter
    (fun (raw, bt, init, rest) ->
       assert_equal ~printer:Yojson.Safe.to_string (bits "Signed" 32) bt;
       if Yojson.Safe.equal init (`String "Init") then
         assert_bool
           "logically used initialized owned values must be converted to mathematical \
            integers"
           (List.exists
              (function
                | `Assoc [ ("Cast", `List [ `String "Integer"; operand ]) ] ->
                  Yojson.Safe.equal (json_field "term" operand) (`Assoc [ ("Sym", raw) ])
                | _ -> false)
              (json_nodes rest)))
    bindings


let aggregate_logic_uses_records_and_finite_maps _ =
  let exported = Lazy.force widths_export in
  let echo = named_export "functions" "aggregate_echo" exported in
  assert_bool
    "the ABI argument must retain its C struct type"
    (has_variant "Struct" (snd (computational_binding echo)));
  let predicate = named_export "predicates" "WidthBlock" exported in
  assert_bool
    "the predicate result must use the logical record representation"
    (has_variant "Record" (json_field "oarg" predicate));
  let update = named_export "logical_functions" "logical_update" exported in
  (match json_list (json_field "args" update) with
   | [ `List [ _; bt ] ] ->
     assert_bool "logical function inputs must use records" (has_variant "Record" bt)
   | _ -> assert_failure "expected the logical struct update's single argument");
  assert_equal (`String "Integer") (json_field "return_bt" update);
  assert_bool
    "logical struct updates must become record updates"
    (List.exists (has_variant "RecordUpdate") (json_nodes update));
  assert_bool
    "aggregate conversion must not introduce unsupported map comprehensions"
    (not (List.exists (has_variant "MapDef") (json_nodes exported)));
  assert_bool
    "array conversions must produce mathematical integer keys and values"
    (List.mem
       (`Assoc [ ("Map", `List [ `String "Integer"; `String "Integer" ]) ])
       (json_nodes exported));
  let types = json_field "types" exported in
  assert_bool
    "the original fixed-size C array layout must remain available to Austen"
    (List.exists
       (function
         | `Assoc fields ->
           Option.equal
             Yojson.Safe.equal
             (List.assoc_opt "kind" fields)
             (Some (`String "array"))
           && Option.equal
                Yojson.Safe.equal
                (List.assoc_opt "length" fields)
                (Some (`Int 2))
         | _ -> false)
       (json_nodes types))


let array_shifts_export_explicit_indices _ =
  let exported = run_export "CN_SHIFT_EXPORT_FIXTURE" in
  let indices =
    List.filter_map
      (function
        | `Assoc [ ("ArrayShift", shift) ] -> Some (json_field "index" shift) | _ -> None)
      (json_nodes exported)
  in
  let uintptr = bits "Unsigned" 64 in
  assert_bool "the fixture must shift an array" (List.length indices > 0);
  List.iter
    (fun index ->
       assert_equal ~printer:Yojson.Safe.to_string uintptr (json_field "bt" index);
       match json_field "term" index with
       | `Assoc [ ("Cast", `List [ target; operand ]) ] ->
         assert_equal ~printer:Yojson.Safe.to_string uintptr target;
         assert_equal (`String "Integer") (json_field "bt" operand)
       | _ -> assert_failure "expected an explicit cast on the array-shift index")
    indices


let next_sym_follows_every_symbol _ =
  let first = Lazy.force widths_export in
  let next =
    match json_field "next_sym" first with
    | `Int next -> next
    | _ -> assert_failure "next_sym must be an integer"
  in
  List.iter
    (function
      | `Assoc fields ->
        (match List.assoc_opt "num" fields with
         | Some (`Int number) ->
           assert_bool "next_sym must follow every generated symbol" (number < next)
         | _ -> ())
      | _ -> ())
    (json_nodes first)


let contains ~needle haystack =
  let n = String.length needle in
  let rec go i =
    i + n <= String.length haystack
    && (String.equal (String.sub haystack i n) needle || go (i + 1))
  in
  go 0


let assert_contains ~needle haystack =
  assert_bool
    (Printf.sprintf "expected %S in %S" needle haystack)
    (contains ~needle haystack)


let reading_uninitialized_outputs_is_diagnosed _ =
  let output = Filename.temp_file "cn-uninit-export" ".json" in
  Fun.protect
    ~finally:(fun () -> Sys.remove output)
    (fun () ->
       let status, stderr =
         run_cn_test [ "export"; Sys.getenv "CN_UNINIT_VALUE_FIXTURE"; "-o"; output ]
       in
       assert_equal ~printer:string_of_process_status (Unix.WEXITED 0) status;
       assert_equal
         ~msg:"only the unsupported function should be omitted"
         [ `String "unaffected" ]
         (Yojson.Safe.from_file output
          |> json_field "functions"
          |> json_list
          |> List.map (json_field "name"));
       assert_contains ~needle:"reading an uninitialized Owned value" stderr)


(* An output path that cannot be written is an ordinary error, not a CN bug,
   whether its parent is a file, is missing, or the path is a directory. *)
let unwritable_output_is_an_ordinary_error _ =
  let file = Filename.temp_file "cn-spec-export-parent" "" in
  let cleanup () = if Sys.file_exists file then Sys.remove file in
  Fun.protect ~finally:cleanup (fun () ->
    List.iter
      (fun path ->
         let status, stderr =
           run_cn_test [ "export"; Sys.getenv "CN_ENUM_ARGUMENT_FIXTURE"; "-o"; path ]
         in
         assert_equal
           ~printer:string_of_process_status
           ~msg:stderr
           (Unix.WEXITED 1)
           status;
         assert_contains ~needle:"cannot write the specification" stderr;
         assert_bool
           ("reported as an internal error: " ^ stderr)
           (not (contains ~needle:"internal error" stderr)))
      [ Filename.concat file "spec.json";
        Filename.concat (file ^ ".missing") "spec.json";
        Filename.get_temp_dir_name ()
      ];
    assert_bool "the file in the way was removed" (Sys.file_exists file))


(* Run [f] on a temporary source file holding [contents] and on the path of an
   empty temporary output file; both are removed afterwards. *)
let with_source ~prefix contents f =
  let source = Filename.temp_file prefix ".c" in
  let output = Filename.temp_file prefix ".json" in
  let cleanup () =
    List.iter
      (fun path -> if Sys.file_exists path then Sys.remove path)
      [ source; output ]
  in
  Fun.protect ~finally:cleanup (fun () ->
    Out_channel.with_open_bin source (fun oc -> output_string oc contents);
    f ~source ~output)


(* An export that writes nothing must not exit successfully, and must not
   leave an earlier file to pass for its output. *)
let empty_export_fails_and_removes_stale_output _ =
  with_source
    ~prefix:"cn-empty-export"
    "struct s { int n; int a[]; };\n\
     int f(struct s *p)\n\
     /*@ requires take v = RW<struct s>(p);\n\
    \    ensures take w = RW<struct s>(p); @*/\n\
     { return 0; }\n"
  @@ fun ~source ~output ->
  Out_channel.with_open_bin output (fun oc -> output_string oc "stale");
  let status, stderr = run_cn_test [ "export"; source; "-o"; output ] in
  assert_equal ~printer:string_of_process_status (Unix.WEXITED 1) status;
  assert_bool "the stale output survived a failed export" (not (Sys.file_exists output));
  assert_contains ~needle:"no specification could be exported" stderr


(* An operator AustenTest lacks costs the function that uses it, not the
   module. *)
let unsupported_operator_skips_one_function _ =
  with_source
    ~prefix:"cn-abs-export"
    "int magnitude(int x)\n\
     /*@ requires abs(x) < 10; @*/\n\
     { return x; }\n\
     int plain(int x)\n\
     /*@ requires x == 1; @*/\n\
     { return x; }\n"
  @@ fun ~source ~output ->
  let status, stderr = run_cn_test [ "export"; source; "-o"; output ] in
  assert_equal ~printer:string_of_process_status ~msg:stderr (Unix.WEXITED 0) status;
  assert_contains ~needle:"cannot represent the `abs` operator" stderr;
  match json_field "functions" (Yojson.Safe.from_file output) with
  | `List [ fn ] -> assert_equal (`String "plain") (json_field "name" fn)
  | json -> assert_failure ("expected only plain, got " ^ Yojson.Safe.to_string json)


(* A ghost parameter costs the function that declares it, not the module. *)
let ghost_parameter_skips_one_function _ =
  with_source
    ~prefix:"cn-ghost-export"
    "int sum(int p)\n\
     /*@ requires cn_ghost integer n; n == p; @*/\n\
     { return p; }\n\
     int plain(int x)\n\
     /*@ requires x == 1; @*/\n\
     { return x; }\n"
  @@ fun ~source ~output ->
  let status, stderr = run_cn_test [ "export"; source; "-o"; output ] in
  assert_equal ~printer:string_of_process_status ~msg:stderr (Unix.WEXITED 0) status;
  assert_contains ~needle:"not exporting sum from" stderr;
  assert_contains ~needle:"cannot represent the ghost parameter n" stderr;
  assert_equal
    ~printer:(String.concat ", ")
    [ "plain" ]
    (exported_names "functions" (Yojson.Safe.from_file output))


(* A definition that needs a flexible array layout costs the definitions
   and functions that depend on it, not the module. *)
let flexible_layout_skips_only_its_dependents _ =
  with_source
    ~prefix:"cn-flex-export"
    "struct flex { int n; int data[]; };\n\
     /*@\n\
     predicate (integer) Flex(pointer p) {\n\
    \  take x = RW<int>(member_shift<struct flex>(p, n));\n\
    \  return 0;\n\
     }\n\
     predicate (integer) Outer(pointer p) {\n\
    \  take x = Flex(p);\n\
    \  return x;\n\
     }\n\
     predicate (integer) Plain(pointer p) {\n\
    \  take x = RW<int>(p);\n\
    \  return 0;\n\
     }\n\
     @*/\n\
     int inc(int x)\n\
     /*@ requires x < 100; ensures return == x + 1; @*/\n\
     { return x + 1; }\n\
     void uses(int *p)\n\
     /*@ requires take v = Outer(p); ensures take w = Outer(p); @*/\n\
     { }\n\
     int dec(int x)\n\
     /*@ requires x > -100; ensures return == x - 1; @*/\n\
     { return x - 1; }\n"
  @@ fun ~source ~output ->
  let status, stderr = run_cn_test [ "export"; source; "-o"; output ] in
  assert_equal ~printer:string_of_process_status ~msg:stderr (Unix.WEXITED 0) status;
  List.iter
    (fun needle -> assert_contains ~needle stderr)
    [ "not exporting predicate Flex from";
      "not exporting predicate Outer from";
      "not exporting uses from";
      "cannot represent predicate Outer, which depends on predicate Flex"
    ];
  let names field = exported_names field (Yojson.Safe.from_file output) in
  assert_equal ~printer:(String.concat ", ") [ "inc"; "dec" ] (names "functions");
  assert_equal ~printer:(String.concat ", ") [ "Plain" ] (names "predicates")


(* The output path of an export is never the source: a failed export removes
   an earlier file there. *)
let export_cannot_replace_source _ =
  let contents = "void f(void) { float x; }\n" in
  with_source ~prefix:"cn-self-export" contents
  @@ fun ~source ~output:hard_link ->
  Sys.remove hard_link;
  Unix.link source hard_link;
  List.iter
    (fun output ->
       let status, stderr = run_cn_test [ "export"; source; "-o"; output ] in
       assert_equal ~printer:string_of_process_status ~msg:stderr (Unix.WEXITED 1) status;
       assert_contains ~needle:"refusing to overwrite it" stderr;
       assert_bool "the source was removed" (Sys.file_exists source);
       assert_equal contents (In_channel.with_open_bin source In_channel.input_all))
    [ source; hard_link ]


module L = Export.Lower
module BT = Cn.BaseTypes
module T = Cn.Terms
module LC = Cn.LogicalConstraints
module LAT = Cn.LogicalArgumentTypes
module RT = Cn.ReturnTypes
module LRT = Cn.LogicalReturnTypes

let cast bt x = Cn.MakeTerm.cast_ bt x L.loc

let bin op a b = L.term BT.Bool (T.Binop (op, a, b))

let integer n = Cn.MakeTerm.int_ n L.loc

(* A helper that could not be built must not stay memoised: asking for it
   again has to fail again, not return the name of a predicate that was never
   defined. *)
let failed_helpers_are_not_memoised _ =
  let c = L.create Cn.Mucore.empty_file in
  let unrepresentable = L.Unrepresentable "an owned byte value" in
  List.iter
    (fun ct ->
       assert_raises unrepresentable (fun () -> L.owner c ct);
       assert_raises unrepresentable (fun () -> L.owner c ct))
    Cn.Sctypes.[ Byte; Array (Byte, Some 2) ];
  assert_equal ~msg:"a failed build left a helper behind" 0 (List.length c.helpers)


let equality_projection_preserves_scalar_ranges _ =
  let x = Sym.fresh "x" in
  let raw = L.sym (Sym.fresh "raw") (BT.Bits (BT.Signed, 8)) in
  let views = L.bind_view Sym.Map.empty x (cast BT.Integer raw) in
  let value = L.sym x BT.Integer in
  let equality left right = LC.T (bin T.EQ left right) in
  List.iter
    (fun n ->
       match L.equality_projection views (equality value (integer n)) with
       | Some
           (LC.T
              (T.IT
                 ( T.Binop
                     (T.EQ, _, T.IT (T.Const (T.Bits ((BT.Signed, 8), literal)), _, _)),
                   _,
                   _ ))) ->
         assert_bool
           "the projected literal must preserve its integer value"
           (Z.equal (Z.of_int n) literal)
       | _ -> assert_failure "expected a signed byte equality projection")
    [ -128; -1; 0; 127 ];
  List.iter
    (fun n ->
       assert_equal None (L.equality_projection views (equality value (integer n))))
    [ -129; 128 ];
  assert_bool
    "constant equality is projected in either operand order"
    (Option.is_some (L.equality_projection views (equality (integer 10) value)));
  List.iter
    (fun (typ, supported) ->
       let y = Sym.fresh "y" in
       let raw_y = L.sym (Sym.fresh "raw_y") typ in
       let views = L.bind_view views y (cast BT.Integer raw_y) in
       assert_equal
         ~msg:"only the same storage signedness and width may share a raw equality"
         supported
         (Option.is_some
            (L.equality_projection views (equality value (L.sym y BT.Integer)))))
    [ (BT.Bits (BT.Signed, 8), true);
      (BT.Bits (BT.Unsigned, 8), false);
      (BT.Bits (BT.Signed, 16), false);
      (BT.Bool, false)
    ]


let equality_projection_respects_scope_and_logic _ =
  let x = Sym.fresh "x" in
  let raw_symbol = Sym.fresh "raw" in
  let raw = L.sym raw_symbol (BT.Bits (BT.Signed, 32)) in
  let converted = cast BT.Integer raw in
  let views = L.bind_view Sym.Map.empty x converted in
  let value = L.sym x BT.Integer in
  let equal = bin T.EQ value (integer 10) in
  let constraint_ = LC.T equal in
  let arithmetic = L.term BT.Integer (T.Binop (T.Add, value, integer 1)) in
  assert_equal
    None
    (L.equality_projection views (LC.T (bin T.EQ arithmetic (integer 11))));
  assert_equal
    None
    (L.equality_projection views (LC.T (bin T.Or equal (Cn.MakeTerm.bool_ true L.loc))));
  assert_equal None (L.equality_projection views (LC.T (bin T.LT value (integer 10))));
  assert_equal None (L.equality_projection (L.bind_view views x (integer 10)) constraint_);
  assert_equal None (L.equality_projection (L.forget_view raw_symbol views) constraint_);
  let alias = Sym.fresh "alias" in
  let aliases = L.bind_view views alias value in
  assert_bool
    "an unchanged scalar alias retains its raw view"
    (Option.is_some
       (L.equality_projection aliases (LC.T (bin T.EQ (L.sym alias BT.Integer) value))));
  let chain =
    LAT.Define
      ( (x, converted),
        L.info,
        LAT.Constraint
          ( constraint_,
            L.info,
            LAT.Define
              ((x, integer 10), L.info, LAT.Constraint (constraint_, L.info, LAT.I ())) )
      )
  in
  match L.project_lat (fun _ () -> ()) Sym.Map.empty chain with
  | LAT.Define
      ( _,
        _,
        LAT.Constraint
          ( _,
            _,
            LAT.Constraint
              (original, _, LAT.Define (_, _, LAT.Constraint (shadowed, _, LAT.I ()))) )
      ) ->
    assert_bool "the original integer equality remains" (LC.equal original constraint_);
    assert_bool
      "a shadowed binding gets no stale raw equality"
      (LC.equal shadowed constraint_)
  | _ ->
    assert_failure "expected one extra equality before the original, with lexical scope"


let equality_projection_reaches_postconditions _ =
  let x = Sym.fresh "x" in
  let raw = L.sym (Sym.fresh "raw") (BT.Bits (BT.Signed, 32)) in
  let views = L.bind_view Sym.Map.empty x (cast BT.Integer raw) in
  let equality = LC.T (bin T.EQ (L.sym x BT.Integer) (integer 10)) in
  let body = LAT.Constraint (equality, L.info, LAT.I ()) in
  let result = AT.Computational ((Sym.fresh "return", BT.Integer), L.info, AT.L body) in
  (match L.project_return views result with
   | AT.Computational
       (_, _, AT.L (LAT.Constraint (_, _, LAT.Constraint (original, _, LAT.I ())))) ->
     assert_bool
       "postconditions retain their integer equality"
       (LC.equal original equality)
   | _ -> assert_failure "an entry alias must remain available in the postcondition");
  let shadowed = AT.Computational ((x, BT.Integer), L.info, AT.L body) in
  match L.project_return views shadowed with
  | AT.Computational (_, _, AT.L (LAT.Constraint (_, _, LAT.I ()))) -> ()
  | _ -> assert_failure "the return binder must shadow an entry view with the same symbol"


let suite =
  "spec export"
  >::: [ "collects referenced symbols" >:: referenced_symbol_is_found;
         "serializes qualifiers" >:: qualifiers_match_austen_serde;
         "serializes exact storage types" >:: exact_storage_types_match_austen_serde;
         "selects linkage owners" >:: linkage_and_owner_selection_are_deterministic;
         "rejects unsupported objects" >:: unsupported_storage_objects_are_refused;
         "exports a spec-less enum-argument function"
         >:: enum_argument_function_is_exported;
         "exports a spec-less enum-return function" >:: enum_return_function_is_exported;
         "exports untestable functions beside testable functions"
         >:: untestable_functions_join_testable_ones;
         "reports an unwritable output path plainly"
         >:: unwritable_output_is_an_ordinary_error;
         "requires an output path" >:: output_path_is_required;
         "keeps finite scalar boundaries and mathematical logic"
         >:: scalar_boundaries_keep_integer_logic;
         "keeps owned values finite and predicate results mathematical"
         >:: owned_boundaries_keep_predicate_values_integer;
         "lowers aggregate logic without changing C layouts"
         >:: aggregate_logic_uses_records_and_finite_maps;
         "exports explicit pointer-width array indices"
         >:: array_shifts_export_explicit_indices;
         "numbers next_sym after every exported symbol" >:: next_sym_follows_every_symbol;
         "forgets helpers that could not be built" >:: failed_helpers_are_not_memoised;
         "fails when nothing can be exported"
         >:: empty_export_fails_and_removes_stale_output;
         "skips a function that uses an unsupported operator"
         >:: unsupported_operator_skips_one_function;
         "skips a function with a ghost parameter" >:: ghost_parameter_skips_one_function;
         "drops only what depends on a flexible array layout"
         >:: flexible_layout_skips_only_its_dependents;
         "refuses an output path that is the source" >:: export_cannot_replace_source;
         "diagnoses reads of uninitialized outputs"
         >:: reading_uninitialized_outputs_is_diagnosed;
         "projects equalities only within the same scalar range"
         >:: equality_projection_preserves_scalar_ranges;
         "keeps equality projections scoped and preserves integer logic"
         >:: equality_projection_respects_scope_and_logic;
         "preserves entry scalar views for postcondition equalities"
         >:: equality_projection_reaches_postconditions
       ]
