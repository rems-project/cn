(* Frontend preparation shared by every `cn test` subcommand: global flags, the
   testing macros, and the well-formedness-checked frontend pipeline. Export and
   testing go through the same preparation, so exported specifications come
   from the same source that testing sees. *)

open Cn
open Cmdliner

(* Preprocessor macros defined for every `cn test` subcommand, and forwarded to
   Austen's build of the same source. Unlike `cn instrument`, testing does not
   define [__CN_INSTRUMENT]. *)
let test_macros = [ ("__CN_TEST", None); ("__AUSTEN_TEST", None) ]

(* The frontend flags, as given on the command line. *)
type args =
  { files : string list;
    cc : string;
    macros : (string * string option) list;
    permissive : bool;
    lexicon : Cerb_frontend.Config.lexicon;
    incl_dirs : string list;
    incl_files : string list;
    debug_level : int;
    print_level : int;
    csv_times : string option;
    stdout_times : bool;
    astprints : Cerb_backend.Pipeline.language list;
    no_inherit_loc : bool;
    magic_comment_char_dollar : bool;
    allow_split_magic_comments : bool
  }

let term : args Term.t =
  let make
        files
        cc
        macros
        permissive
        lexicon
        incl_dirs
        incl_files
        debug_level
        print_level
        csv_times
        stdout_times
        astprints
        no_inherit_loc
        magic_comment_char_dollar
        allow_split_magic_comments
    =
    { files;
      cc;
      macros;
      permissive;
      lexicon;
      incl_dirs;
      incl_files;
      debug_level;
      print_level;
      csv_times;
      stdout_times;
      astprints;
      no_inherit_loc;
      magic_comment_char_dollar;
      allow_split_magic_comments
    }
  in
  Term.(
    const make
    $ Common.Flags.file
    $ Common.Flags.cc
    $ Common.Flags.macros
    $ Common.Flags.permissive
    $ Common.Flags.lexicon
    $ Common.Flags.incl_dirs
    $ Common.Flags.incl_files
    $ Common.Flags.debug_level
    $ Common.Flags.print_level
    $ Common.Flags.csv_times
    $ Common.Flags.stdout_times
    $ Common.Flags.astprints
    $ Common.Flags.no_inherit_loc
    $ Common.Flags.magic_comment_char_dollar
    $ Common.Flags.allow_split_magic_comments)


(* Set the global flags from [a], run the CN frontend on its single source
   file, and call [f] with that file's name and the checked program.
   Linemarkers are kept, so diagnostics cite original source lines. *)
let with_checked_program ?error_exit_code (a : args) ~f =
  Cerb_debug.debug_level := a.debug_level;
  Pp.print_level := a.print_level;
  Sym.executable_spec_enabled := true;
  let filename = Common.there_can_only_be_one ?error_exit_code a.files in
  let handle_error error =
    match error_exit_code with
    | None -> Common.print_type_error_and_exit error
    | Some code ->
      Common.report_type_error ~json:false error;
      exit code
  in
  Common.with_well_formedness_check (* CLI arguments *)
    ~filename
    ~cc:a.cc
    ~macros:(test_macros @ a.macros)
    ~permissive:a.permissive
    ~lexicon:a.lexicon
    ~incl_dirs:a.incl_dirs
    ~incl_files:a.incl_files
    ~csv_times:a.csv_times
    ~stdout_times:a.stdout_times
    ~coq_export_file:None
    ~coq_mucore:false
    ~coq_proof_log:false
    ~coq_check_proof_log:false
    ~astprints:a.astprints
    ~no_inherit_loc:a.no_inherit_loc
    ~magic_comment_char_dollar:a.magic_comment_char_dollar
    ~allow_split_magic_comments:a.allow_split_magic_comments (* Callbacks *)
    ~save_cpp:None
    ~disable_linemarkers:false
    ~handle_error
    ~f:(f ~filename)


(* Where [path] leads, whether or not the file, or the directories above it,
   exist yet. A symbolic link to a file that does not exist yet leads to that
   file. *)
let rec resolve ?(links = 40) path =
  try Unix.realpath path with
  | Unix.Unix_error _ ->
    (match Unix.readlink path with
     | target when links > 0 ->
       resolve
         ~links:(links - 1)
         (if Filename.is_relative target then
            Filename.concat (Filename.dirname path) target
          else
            target)
     | _ | (exception Unix.Unix_error _) ->
       let dir = Filename.dirname path in
       if String.equal dir path then
         path
       else
         Filename.concat (resolve ~links dir) (Filename.basename path))


(* Whether two paths name one file: the same path once links are followed, or
   two names of the same existing file. *)
let same_file p q =
  String.equal (resolve p) (resolve q)
  ||
  match (Unix.stat p, Unix.stat q) with
  | sp, sq -> sp.st_dev = sq.st_dev && sp.st_ino = sq.st_ino
  | exception Unix.Unix_error _ -> false


(* The input file of [a] that writing to [path] would replace, if any. *)
let input_at (a : args) path = List.find_opt (same_file path) (a.files @ a.incl_files)

(* Write the specification module of the checked program to [path]. When
   nothing can be exported the command fails, and an earlier file at [path] is
   removed so that it cannot pass for this export; that includes an unexpected
   failure of the exporter, which is reported as a CN-Export issue. A [path]
   that cannot be written is the user's to fix: it is reported as such and
   nothing is removed. *)
let export_specs ~path ~filename sigma prog5 paused =
  let remove_earlier () =
    match (Unix.lstat path).st_kind with
    | S_REG ->
      (try
         Unix.unlink path;
         " and removed the earlier file"
       with
       | Unix.Unix_error _ -> ", but could not remove the earlier file")
    | _ | (exception Unix.Unix_error _) -> ""
  in
  let specs =
    try TestGeneration.prepare_specs ~filename sigma prog5 paused with
    | e ->
      ignore (remove_earlier ());
      Common.handle_error_with_user_guidance ~label:"CN-Export" e;
      None
  in
  match specs with
  | None ->
    Printf.eprintf
      "cn test export: no specification could be exported from %s; did not write %s%s.\n"
      filename
      path
      (remove_earlier ());
    exit 1
  | Some specs ->
    (try TestGeneration.write_specs ~path specs with
     | Sys_error msg ->
       Printf.eprintf "cn test export: cannot write the specification: %s\n" msg;
       exit 1)
