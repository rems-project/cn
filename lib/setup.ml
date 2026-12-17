open Cerb_backend.Pipeline
module StringSet = Set.Make (String)

let io = default_io_helpers

let impl_name = "gcc_4.9.0_x86_64-apple-darwin10.8.0"

(* A command-line macro definition, as the operand of [-D]. *)
let macro_def = function name, None -> name | name, Some value -> name ^ "=" ^ value

(* Macros the frontend defines for every source it preprocesses. A tool that
   compiles the same source itself (Austen, for `cn test`) must define them
   too, or it builds different code from the code CN checked. *)
let frontend_macros = [ ("DEBUG", None); ("CN_MODE", None) ]

(* adapting code from backend/driver/main.ml *)
let cpp_str cc macros_def incl_dirs incl_files disable_linemarkers =
  String.concat
    " "
    ([ cc ^ " -std=c11 -E -CC -Werror -nostdinc -undef -D__cerb__";
       "-I " ^ Cerb_runtime.in_runtime "libc/include";
       "-I " ^ Cerb_runtime.in_runtime "libcore";
       "-include " ^ Cerb_runtime.in_runtime "libc/include/builtins.h"
     ]
     @ List.map (fun macro -> "-D" ^ macro_def macro) macros_def
     @ List.map (fun str -> "-I " ^ str) incl_dirs
     @ List.map (fun str -> "-include " ^ str) incl_files
     @ List.map (fun macro -> "-D" ^ macro_def macro) frontend_macros
     @ if disable_linemarkers then [ " -P" ] else [])


let conf cc macros incl_dirs incl_files disable_linemarkers astprints save_cpp =
  { debug_level = 0;
    pprints = [];
    astprints;
    ppflags = [];
    ppouts = [];
    typecheck_core = true;
    rewrite_core = true;
    sequentialise_core = true;
    cpp_cmd = cpp_str cc macros incl_dirs incl_files disable_linemarkers;
    cpp_stderr = true;
    cpp_save = save_cpp
  }
