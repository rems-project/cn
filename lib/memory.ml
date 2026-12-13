module CF = Cerb_frontend
module BT = BaseTypes

module IM = struct
  include CF.Impl_mem
  include CF.Mem
end

module OI = CF.Ocaml_implementation
open Sctypes

(* ... adapting from impl_mem *)

let bits_per_byte = 8

let z_of_ival iv = Option.get (IM.eval_integer_value iv)

let int_of_ival iv = Z.to_int (Option.get (IM.eval_integer_value iv))

let size_of_integer_type it = Option.get ((OI.get ()).sizeof_ity it)

let align_of_integer_type it = Option.get ((OI.get ()).alignof_ity it)

let is_signed_integer_type ity = (OI.get ()).is_signed_ity ity

let max_integer_type it = z_of_ival (CF.Impl_mem.max_ival it)

(** The C compiler flag that makes plain [char] behave as in the
    implementation profile, for C that CN generates and compiles (Fulminate,
    [cn test], [cn seq-test]): it must agree with the model the specs were
    written and checked against. GCC and Clang accept it. *)
let cc_char_signedness_flag () =
  if is_signed_integer_type Sctypes.IntegerTypes.Char then
    "-fsigned-char"
  else
    "-funsigned-char"


let min_integer_type it = z_of_ival (CF.Impl_mem.min_ival it)

let size_of_pointer = Option.get (OI.get ()).sizeof_pointer

let align_of_pointer = Option.get (OI.get ()).alignof_pointer

let max_pointer =
  let pointer_bits = size_of_pointer * bits_per_byte in
  Z.sub (Z.pow (Z.of_int 2) pointer_bits) (Z.of_int 1)


let size_of_ctype = function
  | Void -> Cerb_diagnostic.fatal "size_of_ctype applied to void"
  | ct -> Z.to_int (OI.sizeof !Sctypes.tagDefs_ref (to_ctype ct))


let align_of_ctype = function
  | Void -> 1
  | Function _ -> 1
  | ct -> Z.to_int (OI.alignof !Sctypes.tagDefs_ref (Sctypes.to_ctype ct))


let array_cell_offset ct i = size_of_ctype (Array (ct, Some i))

let bt_of_sct = BT.of_sct is_signed_integer_type size_of_ctype

let sbt_of_sct = BaseTypes.Surface.of_sct is_signed_integer_type size_of_ctype

let uintptr_bt = BT.uintptr_bt is_signed_integer_type size_of_ctype

let intptr_bt = BT.intptr_bt is_signed_integer_type size_of_ctype

let size_bt = BT.size_bt is_signed_integer_type size_of_ctype

let size_sbt = BaseTypes.Surface.size_bt is_signed_integer_type size_of_ctype

let sint_bt = bt_of_sct Sctypes.(Integer (Signed Int_))

let sint_sbt = sbt_of_sct Sctypes.(Integer (Signed Int_))

type struct_piece =
  { offset : int;
    size : int;
    member_or_padding : (Id.t * Sctypes.t) option
  }

type struct_member =
  { offset : int;
    size : int;
    member : Id.t;
    ct : Sctypes.t
  }

type flexible_array_member =
  { offset : int;
    member : Id.t * Sctypes.t
  }

type struct_layout = struct_piece list * flexible_array_member option

type struct_decl = struct_layout

type struct_decls = struct_decl Sym.Map.t

let struct_members ((pieces, fam) : struct_layout) =
  ( List.filter_map
      (fun { member_or_padding; _ } -> Option.map fst member_or_padding)
      pieces,
    Option.map (fun f -> fst f.member) fam )


let struct_member_types ((pieces, fam) : struct_layout) =
  ( List.filter_map (fun { member_or_padding; _ } -> member_or_padding) pieces,
    Option.map (fun f -> f.member) fam )


let struct_members' (pieces, fam) =
  let members =
    List.filter_map
      (fun ({ offset; size; member_or_padding } : struct_piece) ->
         Option.map (fun (member, ct) -> { size; offset; member; ct }) member_or_padding)
      pieces
  in
  (members, fam)


let struct_member_offset ((pieces, fam) : struct_layout) member : int option =
  let found_in_pieces =
    List.find_map
      (fun sp ->
         match sp.member_or_padding with
         | Some (member', _) when Id.equal member member' -> Some sp.offset
         | _ -> None)
      pieces
  in
  match (found_in_pieces, fam) with
  | Some i, _ -> Some i
  | None, Some { member = member', _; offset } when Id.equal member member' -> Some offset
  | _ -> None


type union_member =
  { member : Id.t;
    ct : Sctypes.t;
    size : int;
    padding : int
  }

type union_decl = union_member list

type union_decls = union_decl Sym.Map.t

(* tries to implement all_values_representable_in from runtime std.core *)
let all_values_representable_in (ity1, ity2) =
  Z.leq (min_integer_type ity2) (min_integer_type ity1)
  && Z.leq (max_integer_type ity1) (max_integer_type ity2)
