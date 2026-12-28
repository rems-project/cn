module Private : sig
  module SpecExport = SpecExport
end

module Config = TestGenConfig

type engine = TestGenConfig.engine =
  | Bennet
  | Darcy
  | Lucas

type config = TestGenConfig.t

val default_cfg : config

module Options = TestGenConfig.Options

(** Testing roots: specified, non-[main] function definitions that CN can test,
    restricted by [skip_and_only]. *)
val functions_under_test
  :  with_warning:bool ->
  skip_and_only:string list * string list ->
  Cerb_frontend.GenTypes.genTypeCategory Cerb_frontend.AilSyntax.sigma ->
  unit Mucore.file ->
  _ Typing.pause ->
  Test.t list

(** The name a testing root is exported under, by which Austen selects it. *)
val function_name : Test.t -> string

(** The external name given to a static function of the given file, which is the
    one Fulminate gives its wrappers of static functions. *)
val static_name : string -> Sym.t -> string

(** A complete specification module, prepared independently of root selection:
    every representable function definition, in source order, whether or not it
    is a testing root. *)
type exported_specs

(** Prepare the module once before selecting testing roots. Its function order
    fixes Austen's zero-based selectors and is unaffected by [--only]/[--skip].
    [None] when nothing can be exported. *)
val prepare_specs
  :  filename:string ->
  Cerb_frontend.GenTypes.genTypeCategory Cerb_frontend.AilSyntax.sigma ->
  unit Mucore.file ->
  _ Typing.pause ->
  exported_specs option

(** Exported names and their original zero-based Austen dispatch IDs, in module
    order. A selected testing root must occur here before Austen can run it. *)
val exported_functions : exported_specs -> (string * int) list

(** Write a prepared module without repeating extraction or lowering. *)
val write_specs : path:string -> exported_specs -> unit
