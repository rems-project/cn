(* TODO: BCP: Needs a header explaining what it is *)

module StringSet : Set.S with type elt = string

val io : Cerb_backend.Pipeline.io_helpers

val impl_name : string

(** A command-line macro definition, as the operand of [-D]: [NAME] or
    [NAME=VALUE]. *)
val macro_def : string * string option -> string

(** Macros the frontend defines for every source it preprocesses. A tool that
    compiles the same source itself must define them too. *)
val frontend_macros : (string * string option) list

val conf
  :  string ->
  (string * string option) list ->
  string list ->
  string list ->
  bool ->
  Cerb_backend.Pipeline.language list ->
  string option ->
  Cerb_backend.Pipeline.configuration
