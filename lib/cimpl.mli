open Cerb_frontend

val get : unit -> Ocaml_implementation.implementation

val get_int : unit -> IntegerImpl.implementation

val size_of_integer_type : IntegerType.integerType -> int

val align_of_integer_type : IntegerType.integerType -> int

val is_signed_integer_type : IntegerType.integerType -> bool

val size_of_pointer : int

val align_of_pointer : int

val sizeof : Ctype.tag_definitions -> Ctype.ctype -> Z.t

val alignof : Ctype.tag_definitions -> Ctype.ctype -> Z.t

val max_integer_type : IntegerType.integerType -> Z.t

val min_integer_type : IntegerType.integerType -> Z.t
