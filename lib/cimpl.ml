open Cerb_frontend.Ocaml_implementation

let get () = get ()

let get_int () = Cerb_frontend.Implementation.integerImpl (get ())

let size_of_integer_type it = Option.get (sizeof_ity (get ()) it)

let align_of_integer_type it = Option.get (alignof_ity (get ()) it)

let is_signed_integer_type ity = is_signed_ity (get ()) ity

let size_of_pointer = Option.get (sizeof_pointer (get ()))

let align_of_pointer = Option.get (alignof_pointer (get ()))

let sizeof = sizeof (get ())

let alignof = alignof (get ())

open Cerb_frontend.Impl_mem

let max_integer_type it = integer_of_integer_value (max_ival it)

let min_integer_type it = integer_of_integer_value (min_ival it)
