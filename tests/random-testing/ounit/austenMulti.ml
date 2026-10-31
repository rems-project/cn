(* One native Austen campaign owns source-order function clocks and artifacts. *)

open OUnit2
open AustenBuild
open AustenCampaign

let roots = [ "increment"; "decrement"; "twice" ]

let identities = List.mapi (fun id name -> (name, id)) roots

let report ?(functions = identities) = report ~functions

(* Every testing root, unless [extra] narrows the selection. *)
let run_all = run ~select:[]

let batch_campaign _ =
  with_setup
  @@ fun t ->
  install_report t (report ());
  run_all ~extra:[ "--only=twice,decrement,increment"; "--only=decrement" ] t
  |> assert_status 0;
  assert_campaign_arguments ~fn:(String.concat "," roots) t;
  assert_bool "the aggregate report is missing" (Sys.file_exists (report_path t));
  assert_bool
    "the shared findings directory is missing"
    (Sys.is_directory (Filename.concat t.out "findings"))


let filtered_batch _ =
  with_setup
  @@ fun t ->
  install_report t (report ~functions:[ ("decrement", 1); ("twice", 2) ] ());
  run_all
    ~extra:[ "--only=twice,decrement,increment"; "--only=decrement"; "--skip=increment" ]
    t
  |> assert_status 0;
  assert_campaign_arguments ~fn:"decrement,twice" t


let batch_build _ =
  with_setup
  @@ fun t ->
  build ~select:[ "--only=twice,increment" ] t |> assert_status 0;
  assert_build_arguments ~fn:"increment,twice" t;
  assert_bool "build-only created a report" (not (Sys.file_exists (report_path t)))


(* Functions that are not testing roots still occupy dispatch IDs. *)
let sparse_ids_and_nonroots _ =
  with_setup
  @@ fun t ->
  write_file
    t.source
    ("static int helper(void) { return 0; }\n"
     ^ read_file t.source
     ^ "\nint main(void) { return helper(); }\n");
  install_report t (report ~functions:[ ("increment", 1); ("twice", 3) ] ());
  run_all ~extra:[ "--only=twice,increment" ] t |> assert_status 0;
  assert_campaign_arguments ~fn:"increment,twice" t


let map_functions f json =
  replace
    "functions"
    (`List (f (SpecExport.json_list (List.assoc "functions" (fields json)))))
    json


let map_first f =
  map_functions (function first :: rest -> f first :: rest | [] -> assert false)


let invalid_native_report mutate _ =
  with_setup
  @@ fun t ->
  install_report ~exit_code:1 t (mutate (report ~confirmed:1 ()));
  let ((_, stderr) as result) = run_all t in
  assert_status 2 result;
  assert_contains ~needle:(report_path t) stderr


let malformed_native_reports =
  [ ("rejects a missing selected function", map_functions List.tl);
    ("rejects an incorrect original dispatch id", map_first (replace "id" (`Int 7)));
    ( "rejects a renamed function measurement",
      map_first (replace "name" (`String "helper")) );
    ("rejects aggregate dispatch disagreement", replace "dispatched" (`Int 8));
    ( "rejects aggregate postcondition disagreement",
      map_first (replace "post_failed" (`Int 1)) );
    ("rejects a campaign-wide duration", replace "duration" (`Int 10));
    ( "requires the requested function duration",
      replace_in [ "provenance"; "configuration" ] "function_duration_seconds" (`Int 1) );
    ( "rejects findings in a root that dispatched nothing",
      fun json ->
        json |> map_first (replace "dispatched" (`Int 0)) |> replace "dispatched" (`Int 6)
    )
  ]


(* Keep every aggregate consistent, so a campaign that exercised the other
   roots cannot conceal the first root's complete lack of dispatch. *)
let a_zero_dispatch_root_is_not_hidden_by_the_campaign _ =
  with_setup
  @@ fun t ->
  install_report
    t
    (report ()
     |> map_first (replace "dispatched" (`Int 0))
     |> replace "dispatched" (`Int 6));
  let ((_, stderr) as result) = run_all t in
  assert_status 2 result;
  assert_contains ~needle:"zero inputs for increment" stderr


(* Findings in one root are real whatever happened to the others: the run
   keeps its finding status and names the root that was never exercised. *)
let a_zero_dispatch_root_does_not_mask_findings _ =
  with_setup
  @@ fun t ->
  install_report
    ~exit_code:1
    t
    (report ~confirmed:1 ()
     |> map_functions (function
       | first :: second :: rest -> first :: replace "dispatched" (`Int 0) second :: rest
       | _ -> assert false)
     |> replace "dispatched" (`Int 6));
  let ((_, stderr) as result) = run_all t in
  assert_status 1 result;
  assert_contains
    ~needle:"warning: the campaign dispatched zero inputs for decrement"
    stderr;
  assert_contains ~needle:(report_path t) stderr


(* A campaign must not present an earlier run's failing inputs as its own. A
   symbolic link among them is never followed, and files that are not Austen's
   are kept. *)
let stale_findings_are_cleared _ =
  with_setup
  @@ fun t ->
  install_report t (report ());
  run_all t |> assert_status 0;
  let findings = Filename.concat t.out "findings" in
  let kind = Filename.concat findings "postcondition-failing" in
  let kept = Filename.concat t.bin "kept" in
  Sys.mkdir kind 0o700;
  write_file (Filename.concat kind "stale input") "stale";
  write_file kept "kept";
  Unix.symlink t.bin (Filename.concat kind "link");
  write_file (Filename.concat findings "notes.txt") "keep";
  run_all t |> assert_status 0;
  assert_bool
    "a file that is not a finding was removed"
    (Sys.file_exists (Filename.concat findings "notes.txt"));
  assert_bool "a stale finding survived a new campaign" (not (Sys.file_exists kind));
  assert_bool "a symbolic link among the findings was followed" (Sys.file_exists kept)


let suite =
  "austen native function campaigns"
  >::: [ "gives every function its default native budget in one process"
         >:: batch_campaign;
         "applies overlapping selections in source order" >:: filtered_batch;
         "builds the selected suite once" >:: batch_build;
         "preserves sparse original IDs and excludes inactive nonroots"
         >:: sparse_ids_and_nonroots;
         "a zero-dispatch root cannot be hidden by successful roots"
         >:: a_zero_dispatch_root_is_not_hidden_by_the_campaign;
         "a zero-dispatch root does not mask findings in another root"
         >:: a_zero_dispatch_root_does_not_mask_findings;
         "clears findings left by an earlier campaign" >:: stale_findings_are_cleared
       ]
       @ List.map
           (fun (name, mutate) -> name >:: invalid_native_report mutate)
           malformed_native_reports
