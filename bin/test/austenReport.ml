(* Validate the outcome-bearing part of Austen 0.0.1's schema-v1 report.
   A process exit alone cannot establish that a campaign exercised its target. *)

exception Invalid_report of string

let invalid format =
  Printf.ksprintf (fun message -> raise (Invalid_report message)) format


let object_at path = function
  | `Assoc fields ->
    let names = List.map fst fields in
    if List.length names <> List.length (List.sort_uniq String.compare names) then
      invalid "%s contains duplicate fields" path;
    fields
  | _ -> invalid "%s must be an object" path


let field fields name =
  match List.assoc_opt name fields with
  | Some value -> value
  | None -> invalid "missing field %s" name


let string_at path = function
  | `String value -> value
  | _ -> invalid "%s must be a string" path


let bool_at path = function
  | `Bool value -> value
  | _ -> invalid "%s must be a boolean" path


let uint64_max = Z.pred (Z.shift_left Z.one 64)

let counter_at path value =
  let count =
    match value with
    | `Int value -> Z.of_int value
    | `Intlit value ->
      (try Z.of_string value with
       | Invalid_argument _ -> invalid "%s must be a nonnegative integer" path)
    | _ -> invalid "%s must be a nonnegative integer" path
  in
  if Z.sign count < 0 || Z.gt count uint64_max then
    invalid "%s must be a nonnegative 64-bit integer" path;
  count


let expect_string fields name expected =
  let actual = string_at name (field fields name) in
  if not (String.equal actual expected) then
    invalid "%s is %S, expected %S" name actual expected


let expect_bool fields name expected =
  let actual = bool_at name (field fields name) in
  if not (Bool.equal actual expected) then
    invalid "%s is %b, expected %b" name actual expected


let counter ?(prefix = "") fields name = counter_at (prefix ^ name) (field fields name)

let at_most name left right =
  if Z.gt left right then invalid "%s counters are inconsistent" name


(* The campaign's exit status, and the selected functions it never dispatched
   an input to. A campaign without findings that left a function untested is
   invalid, since exit status 0 would claim that function passed. Confirmed
   findings in the other functions stand, so those functions are returned for
   the caller to report beside the findings. *)
type campaign =
  { engine : string;
    functions : (string * int) list; (* name and dispatch ID, in selection order *)
    duration : int; (* seconds per function *)
    seed : string option;
    max_generator_size : int option;
    check_heap_ownership : bool
  }

let validate_completed
      { engine; functions; duration; seed; max_generator_size; check_heap_ownership }
      ~process_exit
      json
  =
  let report = object_at "report" json in
  if not (Z.equal (counter report "schema_version") Z.one) then
    invalid "unsupported schema_version (expected 1)";
  expect_string report "status" "ok";
  expect_string report "stage" "complete";
  (match field report "error" with
   | `Null -> ()
   | _ -> invalid "a completed report must have no error");
  (match (functions, field report "function") with
   | [ (fn, _) ], `String actual when String.equal actual fn -> ()
   | _ :: _ :: _, `Null -> ()
   | _ -> invalid "function does not match the selected functions");
  expect_string report "engine" engine;
  expect_string report "budget" "function-seconds";
  let total_duration = Z.mul (Z.of_int duration) (Z.of_int (List.length functions)) in
  if not (Z.equal (counter report "duration") total_duration) then
    invalid "duration does not match the requested per-function campaign budget";
  let provenance = object_at "provenance" (field report "provenance") in
  let configuration =
    object_at "provenance.configuration" (field provenance "configuration")
  in
  if not (Z.equal (counter configuration "function_duration_seconds") (Z.of_int duration))
  then
    invalid "function_duration_seconds does not match the requested per-function budget";
  Option.iter
    (fun requested ->
       if not (Z.equal (counter report "seed") (Z.of_string requested)) then
         invalid "seed does not match the requested campaign seed")
    seed;
  (* Austen records the size ceiling it applied; without the flag that is its
     own default, which CN does not pin. *)
  Option.iter
    (fun requested ->
       let reported =
         counter ~prefix:"provenance.configuration." configuration "max_generator_size"
       in
       if not (Z.equal reported (Z.of_int requested)) then
         invalid "max_generator_size does not match the requested generator size")
    max_generator_size;
  expect_bool report "check_heap_ownership" check_heap_ownership;
  expect_bool report "effective_check_heap_ownership" check_heap_ownership;
  let seen = counter report "seen" in
  let selected = counter report "selected" in
  let dispatched = counter report "dispatched" in
  if Z.equal dispatched Z.zero then invalid "the campaign dispatched zero inputs";
  at_most "dispatched/selected" dispatched selected;
  at_most "selected/seen" selected seen;
  let oracle = object_at "oracle" (field report "oracle") in
  let oracle_counter = counter ~prefix:"oracle." oracle in
  let parse_rejected = oracle_counter "parse_rejected" in
  let pre_passed = oracle_counter "pre_passed" in
  let pre_failed = oracle_counter "pre_failed" in
  let pre_unsupported = oracle_counter "pre_unsupported" in
  let pre_internal_error = oracle_counter "pre_internal_error" in
  let post_unsupported = oracle_counter "post_unsupported" in
  if not (Z.equal pre_unsupported Z.zero && Z.equal post_unsupported Z.zero) then
    invalid "the oracle reported unsupported results";
  if not (Z.equal pre_internal_error Z.zero) then
    invalid "the oracle reported internal errors";
  at_most "dispatched/passed precondition" dispatched pre_passed;
  let observed = Z.add parse_rejected (Z.add pre_passed pre_failed) in
  at_most "oracle/selected" observed selected;
  let findings = object_at "findings" (field report "findings") in
  expect_string findings "unit" "crashing-executions";
  let confirmed = counter ~prefix:"findings." findings "confirmed" in
  let post_failed = counter ~prefix:"findings." findings "post_failed" in
  (match field findings "capped" with
   | `Bool _ | `Null -> ()
   | _ -> invalid "findings.capped must be a boolean or null");
  if not (Z.equal (counter report "crashes") confirmed) then
    invalid "crashes and findings.confirmed disagree";
  at_most "postcondition failures/confirmed findings" post_failed confirmed;
  at_most "confirmed findings/dispatched" confirmed dispatched;
  let rows =
    match field report "functions" with
    | `List rows -> List.map (object_at "functions entry") rows
    | _ -> invalid "functions must be an array"
  in
  if List.length rows <> List.length functions then
    invalid "functions does not match the selected function count";
  let untested = ref [] in
  List.iter2
    (fun (fn, id) row ->
       expect_string row "name" fn;
       if not (Z.equal (counter ~prefix:"functions." row "id") (Z.of_int id)) then
         invalid "functions entry for %s has the wrong dispatch ID" fn;
       let count = counter ~prefix:("functions." ^ fn ^ ".") row in
       let inputs = count "inputs" in
       let dispatched = count "dispatched" in
       let crashes = count "crashes" in
       let post_failed = count "post_failed" in
       let pre_failed = count "pre_failed" in
       let parse_rejected = count "parse_rejected" in
       if Z.equal dispatched Z.zero then
         if Z.equal confirmed Z.zero then
           invalid "the campaign dispatched zero inputs for %s" fn
         else
           untested := fn :: !untested;
       at_most (fn ^ " dispatched/inputs") dispatched inputs;
       at_most (fn ^ " crashes/dispatched") crashes dispatched;
       at_most (fn ^ " postcondition failures/crashes") post_failed crashes;
       at_most
         (fn ^ " execution/inputs")
         (Z.add dispatched (Z.add pre_failed parse_rejected))
         inputs)
    functions
    rows;
  let sum name =
    List.fold_left
      (fun total row -> Z.add total (counter ~prefix:"functions." row name))
      Z.zero
      rows
  in
  let expect_sum name total =
    if not (Z.equal (sum name) total) then
      invalid "functions.%s does not sum to the campaign counter" name
  in
  List.iter
    (fun name -> expect_sum name (counter report name))
    [ "inputs"; "rejected"; "dispatched"; "crashes" ];
  expect_sum "post_failed" post_failed;
  expect_sum "pre_failed" pre_failed;
  expect_sum "parse_rejected" parse_rejected;
  let expected_exit = if Z.equal confirmed Z.zero then 0 else 1 in
  if not (Z.equal (counter report "exit") (Z.of_int process_exit)) then
    invalid "report exit does not match the Austen process status";
  if process_exit <> expected_exit then
    invalid "Austen process status does not match the confirmed findings";
  (expected_exit, List.rev !untested)


let validate ~path campaign status =
  match status with
  | Unix.WEXITED ((0 | 1) as process_exit) ->
    (try Ok (validate_completed campaign ~process_exit (Yojson.Safe.from_file path)) with
     | Invalid_report message -> Error ("invalid Austen report: " ^ message)
     | Yojson.Json_error message -> Error ("malformed Austen report: " ^ message)
     | Sys_error message -> Error ("cannot read Austen report: " ^ message)
     | Unix.Unix_error (err, _, _) ->
       Error ("cannot read Austen report: " ^ Unix.error_message err))
  | status -> Error ("Austen " ^ Austen.string_of_status status)
