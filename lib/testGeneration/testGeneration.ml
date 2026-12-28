module Private = struct
  module SpecExport = SpecExport
end

module Config = TestGenConfig
module Options = Config.Options

type engine = TestGenConfig.engine =
  | Bennet
  | Darcy
  | Lucas

type config = Config.t

let default_cfg : config = Config.default

let functions_under_test = TestRoots.functions_under_test

type exported_specs = SpecExport.prepared

let prepare_specs = SpecExport.prepare

let exported_functions (specs : exported_specs) = specs.functions

let write_specs = SpecExport.write

let function_name = SpecExport.exported_name

let static_name = SpecExport.static_name
