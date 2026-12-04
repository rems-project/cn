module CF = Cerb_frontend
module BT = BaseTypes
module T = Terms.Normal
module Loc = Locations
module IdSet = Set.Make (Id)
open Pp.Infix

(* Global state: the set of all C-types that might appear as values in Core
   expressions (and so might make it into the SMT problem). We use this to
   construct the C-type-to-integer mapping for the SMT solver. This should
   probably become part of the monadic state of WellTyped instead. *)

module CTS = Set.Make (Sctypes)

let always_interp = MakeTerm.always_interp

let cnBV = BaseTypes.cnBV

let add_ct, get_cts =
  let cts = ref CTS.empty in
  let add_ct ct = cts := CTS.add ct !cts in
  let get_cts () = !cts in
  (add_ct, get_cts)


let maybe_add_ct = function None -> () | Some ct -> add_ct ct

let squotes, warn, dot, string, debug, item, colon, comma =
  Pp.(squotes, warn, dot, string, debug, item, colon, comma)


let warn_integer_bw_operation loc =
  warn loc !^"Treating bitwise operation on integers as uninterpreted."


let warn_integer_nia loc =
  if !always_interp then
    ()
  else
    warn loc !^"Treating non-linear integer arithmetic as uninterpreted."


let allow_implicit_each_bounds : bool ref = ref false

type message =
  | Global of Global.message
  | Mismatch of
      { has : Pp.document;
        expect : Pp.document
      }
  | Generic of Pp.document [@deprecated "Please add a specific constructor"]
  (** TODO remove *)
  | Illtyped_it of
      { it : Pp.document; (** TODO replace with terms *)
        has : Pp.document; (* 'expected' and 'has' as in Kayvan's Core type checker *)
        expected : string;
        reason : string
      }
  | Number_arguments of
      { type_ : [ `Computational | `Ghost | `Other | `Input | `Output ];
        has : int;
        expect : int
      }
  | Unexpected_computational_args_in_lemma
  | Missing_member of Id.t
  | NIA of
      { it : T.t;
        hint : string
      }
  | Empty_pattern
  | Redundant_pattern of Pp.document
  | Unknown_variable of Sym.t
  | Void_ctype of [ `Array_shift | `Sizeof | `RW | `W ]
  | Unbounded_each of
      { q : Sym.t;
        permission : Terms.Normal.t
      }

type error =
  { loc : Locations.t;
    msg : message
  }

type 'a t = Context.t -> ('a * Context.t, error) Result.t

module GlobalReader = struct
  type nonrec 'a t = 'a t

  let return x s = Ok (x, s)

  let bind x f s = match x s with Ok (y, s') -> f y s' | Error err -> Error err

  let get_global () s = Ok (s.Context.global, s)

  let fail loc msg _ = Error { loc; msg = Global msg }
end

module NoSolver = struct
  include GlobalReader
  include Global.Lift (GlobalReader)

  let fail err : 'a t = fun _ -> Error err

  let ( let@ ) = bind

  let get_struct_member_type ~fam_permitted loc tag member =
    let@ decl = get_struct_decl loc tag in
    let@ ty = get_struct_member_type ~fam_permitted loc member decl in
    return ty


  let get_union_member_type loc tag member =
    let@ decl = get_union_decl loc tag in
    let@ ty = get_union_member_type loc member decl in
    return ty


  let pure x s = match x s with Ok (y, _) -> Ok (y, s) | Error err -> Error err

  let update f s = Ok ((), f s)

  let lookup f : _ t = fun s -> Ok (f s, s)

  let bound_a sym = lookup (Context.bound_a sym)

  let bound_l sym = lookup (Context.bound_l sym)

  let get_a sym = lookup (Context.get_a sym)

  let get_l sym = lookup (Context.get_l sym)

  let add_a sym bt info = update (Context.add_a sym bt info)

  let add_l sym bt info = update (Context.add_l sym bt info)

  let lift = function Ok x -> return x | Error x -> fail x

  let run ctxt x = x ctxt
end

open NoSolver

open Effectful.Make (NoSolver)

let ensure_base_type loc ~expect has : unit t =
  if BT.equal has expect then
    return ()
  else
    fail { loc; msg = Mismatch { has = BT.pp has; expect = BT.pp expect } }


let illtyped_index_term (loc : Locations.t) it has ~expected ~reason =
  let reason =
    match reason with
    | Either.Left reason ->
      let head, pos = Locations.head_pos_of_location reason in
      head ^ "\n" ^ pos
    | Either.Right reason -> reason
  in
  { loc; msg = Illtyped_it { it = T.pp it; has = BT.pp has; expected; reason } }


let ensure_bits_type (loc : Loc.t) (has : BT.t) =
  match has with
  | BT.Bits (_sign, _n) -> return ()
  | has -> fail { loc; msg = Mismatch { has = BT.pp has; expect = !^"bitvector" } }


let ensure_z_fits_bits_type loc (sign, n) v =
  if BT.fits_range (sign, n) v then
    return ()
  else (
    let err = !^"Value" ^^^ Pp.z v ^^^ !^"does not fit" ^^^ BT.pp (Bits (sign, n)) in
    (fail { loc; msg = Generic err } [@alert "-deprecated"]))


let ensure_integer_or_bits_type ~reason it =
  let open BT in
  match T.get_bt it with
  | Integer | Bits _ -> return ()
  | _ ->
    let expected = "integer or bitvector type" in
    fail
      (illtyped_index_term
         (T.get_loc it)
         it
         (T.get_bt it)
         ~expected
         ~reason:(Either.Left reason))


let ensure_arith_type ~reason it =
  let open BT in
  match T.get_bt it with
  | Integer | Real | Bits _ -> return ()
  | _ ->
    let expected = "integer, real or bitvector type" in
    fail
      (illtyped_index_term
         (T.get_loc it)
         it
         (T.get_bt it)
         ~expected
         ~reason:(Either.Left reason))


let ensure_set_type ~reason it =
  let open BT in
  match T.get_bt it with
  | Set _ -> return ()
  | _ ->
    let expected = "set" in
    fail
      (illtyped_index_term
         (T.get_loc it)
         it
         (T.get_bt it)
         ~expected
         ~reason:(Either.Left reason))


let ensure_list_type ~reason it =
  let open BT in
  match T.get_bt it with
  | List bt -> return bt
  | _ ->
    let expected = "list" in
    fail
      (illtyped_index_term
         (T.get_loc it)
         it
         (T.get_bt it)
         ~expected
         ~reason:(Either.Left reason))


let ensure_map_type ~reason it =
  let open BT in
  match T.get_bt it with
  | Map (abt, rbt) -> return (abt, rbt)
  | _ ->
    let expected = "map/array" in
    fail
      (illtyped_index_term
         (T.get_loc it)
         it
         (T.get_bt it)
         ~expected
         ~reason:(Either.Left reason))


let ensure_option_type ~reason it =
  let open BT in
  match T.get_bt it with
  | Option bt -> return bt
  | _ ->
    let expected = "option" in
    fail
      (illtyped_index_term
         (T.get_loc it)
         it
         (T.get_bt it)
         ~expected
         ~reason:(Either.Left reason))


let ensure_same_argument_number loc type_ has ~expect =
  if has = expect then
    return ()
  else
    fail { loc; msg = Number_arguments { type_; has; expect } }


let compare_by_fst_id (x, _) (y, _) = Id.compare x y

let correct_members loc (spec : (Id.t * 'a) list) (have : (Id.t * 'b) list) =
  let needed = IdSet.of_list (List.map fst spec) in
  let@ needed =
    ListM.fold_leftM
      (fun needed (id, _) ->
         if IdSet.mem id needed then
           return (IdSet.remove id needed)
         else
           fail { loc; msg = Global (Global.Unexpected_member (List.map fst spec, id)) })
      needed
      have
  in
  match IdSet.elements needed with
  | [] -> return ()
  | missing :: _ -> fail { loc; msg = Missing_member missing }


let correct_members_sorted_annotated loc spec have =
  let@ () = correct_members loc spec have in
  let have = List.sort compare_by_fst_id have in
  let have_annotated =
    List.map2
      (fun (id, bt) (id', x) ->
         assert (Id.equal id id');
         (bt, (id', x)))
      spec
      have
  in
  return have_annotated


let err_if_ct_void loc context ct =
  match ct with Sctypes.Void -> fail { loc; msg = Void_ctype context } | _ -> return ()


module WBT = struct
  open BT

  let is_bt loc =
    let rec aux = function
      | Unit -> return Unit
      | Bool -> return Bool
      | Integer -> return Integer
      | Bits (sign, n) -> return (Bits (sign, n))
      | Real -> return Real
      | MemByte -> return MemByte
      | Alloc_id -> return Alloc_id
      | Loc () -> return (Loc ())
      | CType -> return CType
      | Struct tag ->
        let@ _struct_decl = get_struct_decl loc tag in
        return (Struct tag)
      | Datatype tag ->
        let@ _datatype = get_datatype loc tag in
        return (Datatype tag)
      | Record members ->
        let@ members =
          ListM.mapM
            (fun (id, bt) ->
               let@ bt = aux bt in
               return (id, bt))
            members
        in
        assert (List.sorted_and_unique compare_by_fst_id members);
        return (Record members)
      | Map (abt, rbt) ->
        let@ abt = aux abt in
        let@ rbt = aux rbt in
        return (Map (abt, rbt))
      | List bt ->
        let@ bt = aux bt in
        return (List bt)
      | Tuple bts ->
        let@ bts = ListM.mapM aux bts in
        return (Tuple bts)
      | Set bt ->
        let@ bt = aux bt in
        return (Set bt)
      | Option bt ->
        let@ bt = aux bt in
        return (Option bt)
    in
    fun bt -> aux bt


  let pick_integer_encoding_type loc z =
    match BT.pick_integer_encoding_type z with
    | Some bt -> return bt
    | None ->
      fail
        { loc;
          msg =
            Generic (Pp.item "no standard encoding type for constant" (Pp.z z))
            [@alert "-deprecated"]
        }
end

module WCT = struct
  open Sctypes

  let is_ct loc =
    let rec aux = function
      | Void -> return ()
      | Integer _ -> return ()
      | Array (ct, _) -> aux ct
      | Pointer ct -> aux ct
      | Struct tag ->
        let@ _struct_decl = get_struct_decl loc tag in
        return ()
      | Union tag ->
        let@ _union_decl = get_union_decl loc tag in
        return ()
      | Function ((_, rct), args, _) -> ListM.iterM aux (rct :: List.map fst args)
      | Byte -> return ()
    in
    fun ct -> aux ct
end

type 'a m = 'a t

module WT = struct
  open BaseTypes
  open Terms

  (* let rec check_and_bind_pattern loc bt pat =  *)
  (*   match pat with *)
  (*   | PSym s ->  *)

  let rec check_and_bind_pattern bt (Pat (pat_, _, loc)) =
    match pat_ with
    | PSym s ->
      let@ () = add_l s bt (loc, lazy (Sym.pp s)) in
      return (Pat (PSym s, bt, loc))
    | PWild -> return (Pat (PWild, bt, loc))
    | PConstructor (s, args) ->
      let@ info = get_datatype_constr loc s in
      let@ () = ensure_base_type loc ~expect:bt (Datatype info.datatype_tag) in
      let@ args_annotated = correct_members_sorted_annotated loc info.params args in
      let@ args =
        ListM.mapM
          (fun (bt', (id', pat')) ->
             let@ pat' = check_and_bind_pattern bt' pat' in
             return (id', pat'))
          args_annotated
      in
      return (Pat (PConstructor (s, args), bt, loc))


  let leading_sym_or_wild = function
    | [] -> assert false
    | Pat (pat_, _, _) :: _ ->
      (match pat_ with PSym _ -> true | PWild -> true | PConstructor _ -> false)


  let expand_constr (constr, (constr_info : BT.constr_info)) (case : BT.t pattern list) =
    match case with
    | Pat (PWild, _, loc) :: pats | Pat (PSym _, _, loc) :: pats ->
      Some (List.map (fun (_m, bt) -> Pat (PWild, bt, loc)) constr_info.params @ pats)
    | Pat (PConstructor (constr', args), _, _) :: pats when Sym.equal constr constr' ->
      assert (List.for_all2 (fun (m, _) (m', _) -> Id.equal m m') constr_info.params args);
      Some (List.map snd args @ pats)
    | Pat (PConstructor (_constr', _args), _, _) :: _pats -> None
    | [] -> assert false


  (* copying and adjusting Neel Krishnaswami's pattern.ml code *)
  let rec cases_complete loc (bts : BT.t list) (cases : BT.t pattern list list) =
    match bts with
    | [] ->
      assert (List.for_all (function [] -> true | _ -> false) cases);
      (match cases with
       | [] -> fail { loc; msg = Generic !^"Incomplete pattern" [@alert "-deprecated"] }
       | _ -> return ())
      (* | [_(\*[]*\)] -> return () *)
      (* | _::_::_ -> fail (fun _ -> {loc; msg = Generic !^"Duplicate pattern"}) *)
    | bt :: bts ->
      if List.for_all leading_sym_or_wild cases then
        cases_complete loc bts (List.map List.tl cases)
      else (
        match bt with
        | Unit | Bool | Integer | Bits _ | Real | Alloc_id
        | Loc ()
        | MemByte | CType | Struct _ | Record _ | Map _ | List _ | Tuple _ | Set _
        | Option _ ->
          failwith "revisit for extended pattern language"
        | Datatype s ->
          let@ dt_info = get_datatype loc s in
          ListM.iterM
            (fun constr ->
               let@ constr_info = get_datatype_constr loc constr in
               let relevant_cases =
                 List.filter_map (expand_constr (constr, constr_info)) cases
               in
               let member_bts = List.map snd constr_info.params in
               cases_complete loc (member_bts @ bts) relevant_cases)
            dt_info.constrs)


  let cases_necessary pats =
    (* checking no case is covered by previous cases (not whether a case is covered by a
       collection of previous cases, that's more work to do *)
    let rec covers p1 p2 =
      match (p1, p2) with
      | Pat (PWild, _, _), _ -> true
      | Pat (PSym _, _, _), _ -> true
      | Pat (PConstructor (s1, ps1), _, _), Pat (PConstructor (s2, ps2), _, _)
        when Sym.equal s1 s2 && List.equal Id.equal (List.map fst ps1) (List.map fst ps2)
        ->
        List.for_all2 covers (List.map snd ps1) (List.map snd ps2)
      | _, _ -> false
    in
    let@ _ =
      ListM.fold_leftM
        (fun prev (Pat (_, _, pat_loc) as pat) ->
           match List.find_opt (fun p1 -> covers p1 pat) prev with
           | None -> return (pat :: prev)
           | Some (Pat (case, _, p1_loc)) ->
             let prev_head, prev_pos = Locations.head_pos_of_location p1_loc in
             let case, sym =
               match case with
               | PWild -> ("wildcard", None)
               | PSym sym -> ("variable", Some sym)
               | PConstructor _ -> ("constructor", None)
             in
             let suggestion =
               Option.(
                 value ~default:""
                 @@ map
                      (fun sym ->
                         let str = Sym.pp_string sym in
                         let first_letter = String.unsafe_get str 0 in
                         let first_upper =
                           Char.(equal (uppercase_ascii first_letter) first_letter)
                         in
                         if first_upper then
                           "\nIf this is meant to be an nullary constructor, write `"
                           ^ str
                           ^ " {}` instead"
                         else
                           "")
                      sym)
             in
             let err =
               !^"covered by previous"
               ^^^ !^case
               ^^^ !^"at"
               ^^^ !^prev_head
               ^/^ !^prev_pos
               ^^ !^suggestion
             in
             fail { loc = pat_loc; msg = Redundant_pattern err })
        []
        pats
    in
    return ()


  let rec get_location_for_type = function
    | IT (Apply (name, _args), _, loc) ->
      let@ def = get_logical_function_def loc name in
      return def.loc
    | IT ((MapSet (t, _, _) | Let (_, t)), _, _) -> get_location_for_type t
    | IT (Cons (it, _), _, _) | it -> return @@ T.get_loc it


  let nia_checks it =
    match it with
    | IT (Binop (Mul, t, t'), Integer, loc) ->
      if T.constant t || T.constant t' || !always_interp then
        return ()
      else (
        let msg =
          !^"Neither side of the integer multiplication"
          ^^^ squotes (T.pp it)
          ^^^ !^"is a constant."
        in
        return (warn loc msg))
    | IT (Binop ((Div | Rem | Mod), _t, t'), Integer, loc) ->
      if T.constant t' || !always_interp then
        return ()
      else (
        let msg =
          !^"Division"
          ^^^ squotes (T.pp it)
          ^^^ !^"does not have constant right-hand argument."
        in
        return (warn loc msg))
    | IT (Binop ((ShiftLeft | ShiftRight), _t, t'), Integer, loc) ->
      (match is_const t' with
       | Some (Z z', _) when Z.fits_int z' && Z.geq z' Z.zero -> return ()
       | _ ->
         let msg =
           !^"Integer shift requires non-negative literal in int-range as second \
              argument -- treating underlying exponentiation as uninterpreted"
         in
         return (warn loc msg))
    | IT (Binop (Exp, t, t'), _, loc) ->
      (match (is_const t, is_const t') with
       | Some _, Some ((Z z' | Bits (_, z')), _) when Z.fits_int z' && Z.geq z' Z.zero ->
         return ()
       | Some _, Some _ ->
         let msg =
           !^"Exponent needs to be non-negative literal in int-range -- treating as \
              uninterpreted"
         in
         return (warn loc msg)
       | _ ->
         let msg =
           !^"Exponentiation requires integer literals as arguments -- treating as \
              uninterpreted"
         in
         return (warn loc msg))
    | IT (Binop ((BW_And | BW_Or | BW_Xor), _t, _t'), Integer, loc) ->
      return (warn_integer_bw_operation loc)
    | IT (Binop ((BW_CLZ_Z | BW_CTZ_Z | BW_FFS_Z | BW_FLS_Z), _t, _t'), _, loc) ->
      return (warn_integer_bw_operation loc)
    | _ -> return ()


  (* NOTE: This cannot _check_ what the root type of term is (the type is
     universally quantified) and so is not suitable for catching incorrect
     type annotations. *)
  let rec infer : 'bt. 'bt annot -> T.t m =
    fun it ->
    Pp.debug 22 (lazy (Pp.item "Welltyped.WT.infer" (T.pp it)));
    let (IT (it, _, loc)) = it in
    let@ result =
      match it with
      | Sym s ->
        let@ is_a = bound_a s in
        let@ is_l = bound_l s in
        let@ binding =
          match () with
          | () when is_a -> get_a s
          | () when is_l -> get_l s
          | () -> fail { loc; msg = Unknown_variable s }
        in
        (match binding with
         | BaseType bt -> return (IT (Sym s, bt, loc))
         | Value it -> return it)
      | Const (Z z) -> return (IT (Const (Z z), Integer, loc))
      | Const (Bits ((sign, n), v) as c) ->
        let@ () = ensure_z_fits_bits_type loc (sign, n) v in
        return (IT (Const c, BT.Bits (sign, n), loc))
      | Const (Q q) -> return (IT (Const (Q q), Real, loc))
      | Const (MemByte b) -> return (IT (Const (MemByte b), BT.MemByte, loc))
      | Const (Pointer p) ->
        let@ () =
          if not !cnBV then
            return ()
          else (
            let rs = Option.get (BT.is_bits_bt Memory.uintptr_bt) in
            ensure_z_fits_bits_type loc rs p.addr)
        in
        return (IT (Const (Pointer p), Loc (), loc))
      | Const (Alloc_id p) -> return (IT (Const (Alloc_id p), BT.Alloc_id, loc))
      | Const (Bool b) -> return (IT (Const (Bool b), BT.Bool, loc))
      | Const Unit -> return (IT (Const Unit, BT.Unit, loc))
      | Const (Default bt) ->
        let@ bt = WBT.is_bt loc bt in
        return (IT (Const (Default bt), bt, loc))
      | Const Null -> return (IT (Const Null, BT.Loc (), loc))
      | Const (CType_const ct) ->
        let@ () = WCT.is_ct loc ct in
        add_ct ct;
        return (IT (Const (CType_const ct), BT.CType, loc))
      | Unop (unop, t) ->
        let@ t, ret_bt =
          match unop with
          | Not ->
            let@ t = check loc BT.Bool t in
            return (t, BT.Bool)
          | Negate ->
            let@ t = infer t in
            let@ () = ensure_arith_type ~reason:loc t in
            return (t, T.get_bt t)
          | Abs ->
            let@ t = infer t in
            let@ () =
              match T.get_bt t with
              | Integer | Real -> return ()
              | has ->
                fail
                  { loc;
                    msg = Mismatch { has = BT.pp has; expect = !^"integer or real" }
                  }
            in
            return (t, T.get_bt t)
          | BW_CLZ | BW_CTZ | BW_FFS | BW_FLS ->
            let@ t = infer t in
            let@ () = ensure_bits_type (T.get_loc t) (T.get_bt t) in
            return (t, T.get_bt t)
          | BW_Compl ->
            let@ t = infer t in
            let@ () = ensure_integer_or_bits_type ~reason:loc t in
            return (t, T.get_bt t)
        in
        let it = IT (Unop (unop, t), ret_bt, loc) in
        let@ () = nia_checks it in
        return it
      | Binop (SetMember, t, t') ->
        let@ t = infer t in
        let@ t' = check loc (Set (T.get_bt t)) t' in
        return (IT (Binop (SetMember, t, t'), BT.Bool, loc))
      | Binop (bop, t, t') ->
        let@ t = infer t in
        let@ t' = check (T.get_loc t) (T.get_bt t) t' in
        let arg_check, rbt =
          match bop with
          | Add | Sub | Mul | Div | Exp | Min | Max ->
            (ensure_arith_type ~reason:loc t, T.get_bt t)
          | Rem | Mod | ShiftLeft | ShiftRight | BW_And | BW_Or | BW_Xor ->
            (ensure_integer_or_bits_type ~reason:loc t, T.get_bt t)
          | BW_CLZ_Z | BW_CTZ_Z | BW_FFS_Z | BW_FLS_Z ->
            (ensure_base_type loc ~expect:Integer (T.get_bt t), Integer)
          | LT | LE -> (ensure_arith_type ~reason:loc t, BT.Bool)
          | EQ -> (return (), BT.Bool)
          | LTPointer | LEPointer ->
            (ensure_base_type loc ~expect:(Loc ()) (T.get_bt t), BT.Bool)
          | And | Or | Implies -> (ensure_base_type loc ~expect:Bool (T.get_bt t), BT.Bool)
          | SetUnion | SetIntersection | SetDifference ->
            (ensure_set_type ~reason:loc t, T.get_bt t)
          | Subset -> (ensure_set_type ~reason:loc t, BT.Bool)
          | SetMember -> assert false
        in
        let@ () = arg_check in
        let it = IT (Binop (bop, t, t'), rbt, loc) in
        let@ () = nia_checks it in
        return it
      | ITE (t, t', t'') ->
        let@ t = check loc Bool t in
        let@ t' = infer t' in
        let@ t'' = check (T.get_loc t') (T.get_bt t') t'' in
        return (IT (ITE (t, t', t''), T.get_bt t', loc))
      | EachI ((i1, (s, bt), i2), t) ->
        (* no need to alpha-rename, because context.ml ensures there's no name clashes *)
        let@ bt = WBT.is_bt loc bt in
        let@ () =
          if !cnBV then
            let@ () = ensure_bits_type loc bt in
            let rs = Option.get (BT.is_bits_bt bt) in
            let@ () = ensure_z_fits_bits_type loc rs (Z.of_int i1) in
            ensure_z_fits_bits_type loc rs (Z.of_int i2)
          else
            ensure_base_type loc ~expect:Integer bt
        in
        let@ t =
          pure
            (let@ () = add_l s bt (loc, lazy (Pp.string "forall-var")) in
             check loc Bool t)
        in
        return (IT (EachI ((i1, (s, bt), i2), t), BT.Bool, loc))
      | Tuple ts ->
        let@ ts = ListM.mapM infer ts in
        let bts = List.map T.get_bt ts in
        return (IT (Tuple ts, BT.Tuple bts, loc))
      | NthTuple (n, t') ->
        let@ t' = infer t' in
        let@ item_bt =
          match T.get_bt t' with
          | Tuple bts ->
            (match List.nth_opt bts n with
             | Some t -> return t
             | None ->
               let expected = string_of_int n ^ "-tuple" in
               fail
                 (illtyped_index_term
                    loc
                    t'
                    (Tuple bts)
                    ~expected
                    ~reason:(Either.Left loc)))
          | has ->
            fail
              (illtyped_index_term
                 loc
                 t'
                 has
                 ~expected:"tuple"
                 ~reason:(Either.Right "not a tuple"))
        in
        return (IT (NthTuple (n, t'), item_bt, loc))
      | Struct (tag, members) ->
        let@ layout = get_struct_decl loc tag in
        let decl_members, _fam = Memory.struct_member_types layout in
        let@ () = correct_members loc decl_members members in
        (* "sort" according to declaration *)
        let@ members_sorted =
          ListM.mapM
            (fun (id, ct) ->
               let@ t =
                 check loc (Memory.bt_of_sct ct) (List.assoc Id.equal id members)
               in
               return (id, t))
            decl_members
        in
        assert (List.length members_sorted = List.length members);
        return (IT (Struct (tag, members_sorted), BT.Struct tag, loc))
      | StructMember (t, member) ->
        let@ t = infer t in
        let@ tag =
          match T.get_bt t with
          | Struct tag -> return tag
          | has ->
            let expected = "struct" in
            let reason = Either.Left loc in
            fail (illtyped_index_term loc t has ~expected ~reason)
        in
        let@ field_ct = get_struct_member_type ~fam_permitted:false loc tag member in
        return (IT (StructMember (t, member), Memory.bt_of_sct field_ct, loc))
      | StructUpdate ((t, member), v) ->
        let@ t = infer t in
        let@ tag =
          match T.get_bt t with
          | Struct tag -> return tag
          | has ->
            (* this case should have been caught by compile.ml *)
            let expected = "struct" in
            let reason = Either.Left (T.get_loc t) in
            fail (illtyped_index_term loc t has ~expected ~reason)
        in
        let@ field_ct = get_struct_member_type ~fam_permitted:false loc tag member in
        let@ v = check (T.get_loc t) (Memory.bt_of_sct field_ct) v in
        return (IT (StructUpdate ((t, member), v), BT.Struct tag, loc))
      | Record members ->
        assert (List.sorted_and_unique compare_by_fst_id members);
        let@ members =
          ListM.mapM
            (fun (id, t) ->
               let@ t = infer t in
               return (id, t))
            members
        in
        let member_types = List.map (fun (id, t) -> (id, T.get_bt t)) members in
        return (IT (Terms.Record members, BT.Record member_types, loc))
      | RecordMember (t, member) ->
        let@ t = infer t in
        let@ members =
          match T.get_bt t with
          | Record members -> return members
          | has ->
            let expected = "struct" in
            let reason = Either.Left loc in
            fail (illtyped_index_term loc t has ~expected ~reason)
        in
        let@ bt =
          match List.assoc_opt Id.equal member members with
          | Some bt -> return bt
          | None ->
            let expected = "struct with member " ^ Id.get_string member in
            let reason = Either.Left loc in
            fail (illtyped_index_term loc t (T.get_bt t) ~expected ~reason)
        in
        return (IT (RecordMember (t, member), bt, loc))
      | RecordUpdate ((t, member), v) ->
        let@ t = infer t in
        let@ members =
          match T.get_bt t with
          | Record members -> return members
          | has ->
            let expected = "struct" in
            let reason = Either.Left loc in
            fail (illtyped_index_term loc t has ~expected ~reason)
        in
        let@ bt =
          match List.assoc_opt Id.equal member members with
          | Some bt -> return bt
          | None ->
            let expected = "struct with member " ^ Id.get_string member in
            let reason = Either.Left loc in
            fail (illtyped_index_term loc t (T.get_bt t) ~expected ~reason)
        in
        let@ v = check (T.get_loc t) bt v in
        return (IT (RecordUpdate ((t, member), v), T.get_bt t, loc))
      | Cast (target_bt, t) ->
        let@ t = infer t in
        let source_bt = T.get_bt t in
        let@ target_bt = WBT.is_bt loc target_bt in
        let cast_ok =
          match (source_bt, target_bt) with
          | Integer, Real -> true
          | Real, Integer -> true
          | Bits _, Bits _ -> true
          | Bits _, Loc () -> !cnBV
          | Loc (), Bits _ -> !cnBV
          | Integer, Loc () -> not !cnBV
          | Loc (), Integer -> not !cnBV
          | Loc (), Alloc_id -> true
          | MemByte, Bits _ -> true
          | MemByte, Integer -> true
          | MemByte, Option Alloc_id -> true
          | _, _ -> false
        in
        let@ () =
          if cast_ok then
            return ()
          else (
            let msg =
              !^"Unsupported cast from"
              ^^^ BT.pp source_bt
              ^^^ !^"to"
              ^^^ BT.pp target_bt
              ^^ dot
            in
            fail { loc; msg = Generic msg [@alert "-deprecated"] })
        in
        return (IT (Cast (target_bt, t), target_bt, loc))
      | MemberShift (t, tag, member) ->
        let@ t = check loc (Loc ()) t in
        let@ su = get_struct_or_union_decl loc tag in
        let@ () =
          match su with
          | `Struct decl ->
            let@ _ty = get_struct_member_type ~fam_permitted:true loc tag member in
            if !cnBV then (
              let o = Option.get (Memory.struct_member_offset decl member) in
              let rs = Option.get (BT.is_bits_bt Memory.uintptr_bt) in
              ensure_z_fits_bits_type loc rs (Z.of_int o))
            else
              return ()
          | `Union _decl ->
            let@ _ty = get_union_member_type loc tag member in
            return ()
        in
        (* looking at solver mapping *)
        return (IT (MemberShift (t, tag, member), BT.Loc (), loc))
      | ArrayShift { base; ct; index } ->
        let@ () = WCT.is_ct loc ct in
        let@ () = err_if_ct_void loc `Array_shift ct in
        let@ base = check loc (Loc ()) base in
        let@ index = infer index in
        let@ index =
          if !cnBV then
            let@ () = ensure_bits_type loc (T.get_bt index) in
            return Terms.(IT (Cast (Memory.uintptr_bt, index), Memory.uintptr_bt, loc))
          else
            let@ () = ensure_base_type loc ~expect:Integer (T.get_bt index) in
            return index
        in
        return (IT (ArrayShift { base; ct; index }, BT.Loc (), loc))
      | AddrAllocId { addr; allocid } ->
        let@ addr = check loc Memory.uintptr_bt addr in
        let@ allocid = check loc Alloc_id allocid in
        return (IT (AddrAllocId { addr; allocid }, BT.Loc (), loc))
      | HasAllocId ptr ->
        let@ ptr = check loc (Loc ()) ptr in
        return (IT (HasAllocId ptr, BT.Bool, loc))
      | SizeOf ct ->
        let@ () = WCT.is_ct loc ct in
        let@ () = err_if_ct_void loc `Sizeof ct in
        let@ () =
          if !cnBV then (
            let sz = Memory.size_of_ctype ct in
            let rs = Option.get (BT.is_bits_bt Memory.size_bt) in
            ensure_z_fits_bits_type loc rs (Z.of_int sz))
          else
            return ()
        in
        return (IT (SizeOf ct, Memory.size_bt, loc))
      | OffsetOf (tag, member) ->
        let@ def = get_struct_or_union_decl loc tag in
        let@ o =
          match def with
          | `Struct decl ->
            let@ _ty = get_struct_member_type ~fam_permitted:true loc tag member in
            return (Option.get (Memory.struct_member_offset decl member))
          | `Union _decl ->
            let@ _ty = get_union_member_type loc tag member in
            return 0
        in
        let@ () =
          if !cnBV then (
            let rs = Option.get (BT.is_bits_bt Memory.size_bt) in
            ensure_z_fits_bits_type loc rs (Z.of_int o))
          else
            return ()
        in
        return (IT (OffsetOf (tag, member), Memory.size_bt, loc))
      | Aligned t ->
        let@ t_t = check loc (Loc ()) t.t in
        let@ t_align = check loc Memory.uintptr_bt t.align in
        return (IT (Aligned { t = t_t; align = t_align }, BT.Bool, loc))
      | Representable (ct, t) ->
        let@ () = WCT.is_ct loc ct in
        let@ t = check loc (Memory.bt_of_sct ct) t in
        return (IT (Representable (ct, t), BT.Bool, loc))
      | Good (ct, t) ->
        let@ () = WCT.is_ct loc ct in
        let@ t = check loc (Memory.bt_of_sct ct) t in
        return (IT (Good (ct, t), BT.Bool, loc))
      | WrapI (ity, t) ->
        let@ () = WCT.is_ct loc (Integer ity) in
        let@ t = infer t in
        let@ () =
          if !cnBV then
            ensure_bits_type loc (T.get_bt t)
          else
            ensure_base_type loc ~expect:Integer (T.get_bt t)
        in
        return (IT (WrapI (ity, t), Memory.bt_of_sct (Integer ity), loc))
      | Nil bt ->
        let@ bt = WBT.is_bt loc bt in
        return (IT (Nil bt, BT.List bt, loc))
      | Cons (t1, t2) ->
        let@ t1 = infer t1 in
        let t1_loc = T.get_loc t1 in
        let t1_bt = T.get_bt t1 in
        (* This is all a little more complicated than ideal because we use the type of the
           first element of a list literal (currently always non-empty) is used to
           annotate the (Nil bt), and so _its_ location is the one which must be passed to
           `check` - not that of the nearest (Cons _). Without all of this, we would get
           this: ``` tests/cn/repeat.c:12:16: error: Type error [true,false,3] ^
           Expression 'nil<bool>' has type 'list<bool>'. I expected it to have type
           'list<integer>' because of tests/cn/repeat.c:12:14: [true,false,3] ^ ``` *)
        let rest, last =
          let rec to_list = function
            | IT (Cons (elem, tl), _, loc) ->
              let rest, last = to_list tl in
              ((elem, loc) :: rest, last)
            | it -> ([], it)
          in
          to_list t2
        in
        let@ rest =
          let check_elem (elem, loc) =
            let@ elem = check t1_loc t1_bt elem in
            return (elem, loc)
          in
          ListM.mapM check_elem rest
        in
        let@ last = check t1_loc (List t1_bt) last in
        let cons (hd, loc) tl = IT (Cons (hd, tl), BT.List t1_bt, loc) in
        return (List.fold_right cons ((t1, loc) :: rest) last)
      | Head t ->
        let@ t = infer t in
        let@ bt = ensure_list_type t ~reason:loc in
        return (IT (Head t, bt, loc))
      | Tail t ->
        let@ t = infer t in
        let@ bt = ensure_list_type t ~reason:loc in
        return (IT (Tail t, BT.List bt, loc))
      | MapConst (index_bt, t) ->
        let@ index_bt = WBT.is_bt loc index_bt in
        let@ t = infer t in
        return (IT (MapConst (index_bt, t), BT.Map (index_bt, T.get_bt t), loc))
      | MapSet (t1, t2, t3) ->
        let@ t1 = infer t1 in
        let@ abt, rbt = ensure_map_type ~reason:loc t1 in
        let@ t2 = check (T.get_loc t1) abt t2 in
        let@ t3 = check (T.get_loc t1) rbt t3 in
        return (IT (MapSet (t1, t2, t3), T.get_bt t1, loc))
      | MapGet (t, arg) ->
        let@ t = infer t in
        let@ abt, bt = ensure_map_type ~reason:loc t in
        let@ arg = check (T.get_loc t) abt arg in
        return (IT (MapGet (t, arg), bt, loc))
      | MapDef ((s, abt), body) ->
        (* no need to alpha-rename, because context.ml ensures there's no name clashes *)
        let@ abt = WBT.is_bt loc abt in
        pure
          (let@ () = add_l s abt (loc, lazy (Pp.string "map-def-var")) in
           let@ body = infer body in
           return (IT (MapDef ((s, abt), body), Map (abt, T.get_bt body), loc)))
      | Apply (name, args) ->
        let@ def = get_logical_function_def loc name in
        let has_args, expect_args = (List.length args, List.length def.args) in
        let@ () = ensure_same_argument_number loc `Ghost has_args ~expect:expect_args in
        let@ args =
          ListM.map2M
            (fun has_arg (_, def_arg_bt) ->
               (* TODO - add location information to binders *)
               check def.loc def_arg_bt has_arg)
            args
            def.args
        in
        return (IT (Apply (name, args), def.return_bt, loc))
      | Let ((name, t1), t2) ->
        let@ t1 = infer t1 in
        pure
          (let@ () = add_l name (T.get_bt t1) (loc, lazy (Pp.string "let-var")) in
           (* let@ () = add_c loc (LC.T (T.def_ name t1 loc)) in *)
           let@ t2 = infer t2 in
           return (IT (Let ((name, t1), t2), T.get_bt t2, loc)))
      | Constructor (s, args) ->
        let@ info = get_datatype_constr loc s in
        let@ args_annotated = correct_members_sorted_annotated loc info.params args in
        let@ args =
          ListM.mapM
            (fun (bt', (id', t')) ->
               (* TODO - add location information to binders *)
               let@ t' = check loc bt' t' in
               return (id', t'))
            args_annotated
        in
        return (IT (Constructor (s, args), Datatype info.datatype_tag, loc))
      | Match (e, cases) ->
        let@ e = infer e in
        let@ rbt, cases =
          ListM.fold_leftM
            (fun (rbt, acc) (pat, body) ->
               pure
                 (let@ pat = check_and_bind_pattern (T.get_bt e) pat in
                  let@ body =
                    match rbt with None -> infer body | Some rbt -> check loc rbt body
                  in
                  return (Some (T.get_bt body), acc @ [ (pat, body) ])))
            (None, [])
            cases
        in
        let@ () =
          cases_complete loc [ T.get_bt e ] (List.map (fun (pat, _) -> [ pat ]) cases)
        in
        let@ () = cases_necessary (List.map (fun (pat, _) -> pat) cases) in
        let@ rbt =
          match rbt with
          | None -> fail { loc; msg = Empty_pattern }
          | Some rbt -> return rbt
        in
        return (IT (Match (e, cases), rbt, loc))
      | CN_None bt ->
        let@ bt = WBT.is_bt loc bt in
        return (IT (CN_None bt, Option bt, loc))
      | CN_Some t ->
        let@ t = infer t in
        let bt = T.get_bt t in
        return (IT (CN_Some t, Option bt, loc))
      | IsSome t ->
        let@ t = infer t in
        return (IT (IsSome t, Bool, loc))
      | GetOpt t ->
        let@ t = infer t in
        let@ bt = ensure_option_type ~reason:loc t in
        return (IT (GetOpt t, bt, loc))
      | FromBytes (ct, t) ->
        let@ () = WCT.is_ct loc ct in
        let n = Memory.size_of_ctype ct in
        let tbt = BT.Tuple (List.init n (fun _ -> Option MemByte)) in
        let@ t = check loc tbt t in
        let bt = Memory.bt_of_sct ct in
        return (IT (FromBytes (ct, t), bt, loc))
      | FromBytesInit (ct, t) ->
        let@ () = WCT.is_ct loc ct in
        let n = Memory.size_of_ctype ct in
        let tbt = BT.Tuple (List.init n (fun _ -> Option MemByte)) in
        let@ t = check loc tbt t in
        return (IT (FromBytesInit (ct, t), BT.Bool, loc))
      | FromBytesGood (ct, t) ->
        let@ () = WCT.is_ct loc ct in
        let n = Memory.size_of_ctype ct in
        let tbt = BT.Tuple (List.init n (fun _ -> Option MemByte)) in
        let@ t = check loc tbt t in
        return (IT (FromBytesGood (ct, t), BT.Bool, loc))
    in
    Pp.debug 22 (lazy (Pp.item "Welltyped.WT.infer: inferred" (T.pp_with_typ result)));
    return result


  and check expect_loc expect_ls it =
    let@ ls = WBT.is_bt expect_loc expect_ls in
    let@ it = infer it in
    let@ loc = get_location_for_type it in
    if BT.equal ls (T.get_bt it) then
      return it
    else (
      let expected = Pp.plain @@ BT.pp ls in
      let reason = Either.Left expect_loc in
      fail (illtyped_index_term loc it (T.get_bt it) ~expected ~reason))
end

let default_quantifier_bt = BT.default_quantifier_bt


(* Throws a warning when the given index term is not of type
   `default_quantifier_bt`. *)
let warn_when_not_quantifier_bt
      (ident : string)
      (loc : Locations.t)
      (bt : BaseTypes.t)
      (sym : Pp.document)
  : unit
  =
  if not (BT.equal bt default_quantifier_bt) then
    warn
      loc
      (squotes (string ident)
       ^^^ !^"prefers a"
       ^^^ squotes (BT.pp default_quantifier_bt)
       ^^ !^", but"
       ^^^ (squotes sym ^^^ !^"has type")
       ^^^ squotes (BaseTypes.pp bt)
       ^^ dot)


module WReq = struct
  module Req = Request
  open MakeTerm

  let bounds_each q permission =
    Option.is_some (TermBounds.get_lower_bound_opt q permission)
    && Option.is_some (TermBounds.get_upper_bound_opt q permission)


  let welltyped loc r =
    Pp.debug 22 (lazy (Pp.item "WReq: checking" (Req.pp r)));
    let@ spec_iargs =
      match Req.get_name r with
      | Owned (ct, init) ->
        let tag = match init with Req.Init -> `RW | Uninit -> `W in
        let@ () = WCT.is_ct loc ct in
        let@ () = err_if_ct_void loc tag ct in
        return []
      | PName name ->
        let@ def = get_resource_predicate_def loc name in
        return def.iargs
    in
    match r with
    | P p ->
      let@ pointer = WT.check loc (BT.Loc ()) p.pointer in
      let has_iargs, expect_iargs = (List.length p.iargs, List.length spec_iargs) in
      (* +1 because of pointer argument *)
      let@ () =
        ensure_same_argument_number loc `Input (1 + has_iargs) ~expect:(1 + expect_iargs)
      in
      let@ iargs =
        ListM.map2M
          (fun (_, expected) arg -> WT.check loc expected arg)
          spec_iargs
          p.iargs
      in
      return (Req.P { name = p.name; pointer; iargs })
    | Q p ->
      (* no need to alpha-rename, because context.ml ensures there's no name clashes *)
      let@ pointer = WT.check loc (BT.Loc ()) p.pointer in
      let@ qbt = WBT.is_bt loc (snd p.q) in
      let@ () =
        if !cnBV then
          ensure_bits_type loc qbt
        else
          ensure_base_type loc ~expect:Integer qbt
      in
      assert (BT.equal (snd p.q) qbt);
      (*normalisation does not change bit types. If this assertion fails, we have to
        adjust the later code to use qbt.*)
      warn_when_not_quantifier_bt "each" loc qbt (Sym.pp (fst p.q));
      (* The location is not quite right here (should point to the
         array_shift<>() itself rather than the pointer) but it's good enough
         for now. *)
      let@ () = err_if_ct_void (T.get_loc p.pointer) `Array_shift p.step in
      let@ permission, iargs =
        pure
          (let@ () = add_l (fst p.q) (snd p.q) (loc, lazy (Pp.string "forall-var")) in
           let@ permission = WT.check loc BT.Bool p.permission in
           let has_iargs, expect_iargs = (List.length p.iargs, List.length spec_iargs) in
           (* +1 because of pointer argument *)
           let@ () =
             ensure_same_argument_number
               loc
               `Input
               (1 + has_iargs)
               ~expect:(1 + expect_iargs)
           in
           let@ iargs =
             ListM.map2M
               (fun (_, expected) arg -> WT.check loc expected arg)
               spec_iargs
               p.iargs
           in
           return (permission, iargs))
      in
      let@ () =
        if (not !allow_implicit_each_bounds) && not (bounds_each p.q permission) then
          fail { loc; msg = Unbounded_each { q = fst p.q; permission } }
        else
          return ()
      in
      return
        (Req.Q
           { name = p.name;
             pointer;
             q = p.q;
             q_loc = p.q_loc;
             step = p.step;
             permission;
             iargs
           })
end

module WRS = struct
  let oarg_bt_of_pred loc = function
    | Request.Owned (ct, _init) -> return (Memory.bt_of_sct ct)
    | Request.PName pn ->
      let@ def = get_resource_predicate_def loc pn in
      return (snd def.oarg)


  let oarg_bt loc = function
    | Request.P pred -> oarg_bt_of_pred loc pred.name
    | Request.Q pred ->
      let@ item_bt = oarg_bt_of_pred loc pred.name in
      return (BT.make_map_bt (snd pred.q) item_bt)


  let welltyped loc (resource, bt) =
    let@ resource = WReq.welltyped loc resource in
    let@ bt = WBT.is_bt loc bt in
    let@ oarg_bt = oarg_bt loc resource in
    let@ () = ensure_base_type loc ~expect:oarg_bt bt in
    return (resource, bt)
end

module WLC = struct
  module LC = LogicalConstraints

  let welltyped loc lc =
    match lc with
    | LC.T it ->
      let@ it = WT.check loc BT.Bool it in
      return (LC.T it)
    | LC.Forall ((s, bt), it) ->
      (* no need to alpha-rename, because context.ml ensures there's no name clashes *)
      let@ bt = WBT.is_bt loc bt in
      pure
        (let@ () = add_l s bt (loc, lazy (Pp.string "forall-var")) in
         let@ it = WT.check loc BT.Bool it in
         return (LC.Forall ((s, bt), it)))
end

module WLRT = struct
  module LRT = LogicalReturnTypes

  let welltyped lrt =
    let rec aux = function
      | LRT.Define ((s, it), ((loc, _) as info), lrt) ->
        (* no need to alpha-rename, because context.ml ensures there's no name clashes *)
        let@ it = WT.infer it in
        let@ () = add_l s (T.get_bt it) (loc, lazy (Pp.string "let-var")) in
        let@ lrt = aux lrt in
        return (LRT.Define ((s, it), info, lrt))
      | Resource ((s, (re, re_oa_spec)), ((loc, _) as info), lrt) ->
        (* no need to alpha-rename, because context.ml ensures there's no name clashes *)
        let@ re, re_oa_spec = WRS.welltyped loc (re, re_oa_spec) in
        let@ () = add_l s re_oa_spec (loc, lazy (Pp.string "let-var")) in
        let@ lrt = aux lrt in
        return (LRT.Resource ((s, (re, re_oa_spec)), info, lrt))
      | Constraint (lc, info, lrt) ->
        let@ lc = WLC.welltyped (fst info) lc in
        let@ lrt = aux lrt in
        return (LRT.Constraint (lc, info, lrt))
      | I -> return LRT.I
    in
    pure (aux lrt)
end

module WRT = struct
  let pp = ReturnTypes.pp

  let welltyped rt =
    pure
      (match rt with
       | ReturnTypes.Computational ((name, bt), info, lrt) ->
         (* no need to alpha-rename, because context.ml ensures there's no name clashes *)
         let@ bt = WBT.is_bt (fst info) bt in
         let@ () = add_a name bt (fst info, lazy (Sym.pp name)) in
         let@ lrt = WLRT.welltyped lrt in
         return (ReturnTypes.Computational ((name, bt), info, lrt)))
end

module WFalse = struct
  type _t = False.t

  let _subst = False.subst

  let pp = False.pp

  let welltyped False.False = return False.False
end

module WLAT = struct
  module LAT = LogicalArgumentTypes

  let welltyped i_welltyped i_pp kind loc (at : 'i LAT.t) : 'i LAT.t m =
    debug
      12
      (lazy
        (item ("checking wf of " ^ kind ^ " at " ^ Loc.to_string loc) (LAT.pp i_pp at)));
    let rec aux = function
      | LAT.Define ((s, it), info, at) ->
        (* no need to alpha-rename, because context.ml ensures there's no name clashes *)
        let@ it = WT.infer it in
        let@ () = add_l s (T.get_bt it) (loc, lazy (Pp.string "let-var")) in
        let@ at = aux at in
        return (LAT.Define ((s, it), info, at))
      | LAT.Resource ((s, (re, re_oa_spec)), ((loc, _) as info), at) ->
        (* no need to alpha-rename, because context.ml ensures there's no name clashes *)
        let@ re, re_oa_spec = WRS.welltyped (fst info) (re, re_oa_spec) in
        let@ () = add_l s re_oa_spec (loc, lazy (Pp.string "let-var")) in
        let@ at = aux at in
        return (LAT.Resource ((s, (re, re_oa_spec)), info, at))
      | LAT.Constraint (lc, info, at) ->
        let@ lc = WLC.welltyped (fst info) lc in
        let@ at = aux at in
        return (LAT.Constraint (lc, info, at))
      | LAT.I i ->
        let@ i = i_welltyped i in
        return (LAT.I i)
    in
    pure (aux at)
end

module WAT = struct
  module AT = ArgumentTypes

  let welltyped i_welltyped i_pp kind loc (at : 'i AT.t) : 'i AT.t m =
    debug
      12
      (lazy
        (item ("checking wf of " ^ kind ^ " at " ^ Loc.to_string loc) (AT.pp i_pp at)));
    let rec aux = function
      | AT.Computational ((name, bt), info, at) ->
        (* no need to alpha-rename, because context.ml ensures there's no name clashes *)
        let@ bt = WBT.is_bt (fst info) bt in
        let@ () = add_a name bt (fst info, lazy (Sym.pp name)) in
        let@ at = aux at in
        return (AT.Computational ((name, bt), info, at))
      | AT.Ghost ((name, bt), info, at) ->
        (* no need to alpha-rename, because context.ml ensures there's no name clashes *)
        let@ bt = WBT.is_bt (fst info) bt in
        let@ () = add_l name bt (fst info, lazy (Sym.pp name)) in
        let@ at = aux at in
        return (AT.Ghost ((name, bt), info, at))
      | AT.L at ->
        let@ at = WLAT.welltyped i_welltyped i_pp kind loc at in
        return (AT.L at)
    in
    pure (aux at)
end

module WFT = struct
  let welltyped = WAT.welltyped (fun rt -> pure (WRT.welltyped rt)) WRT.pp
end

(*
   module WLT = struct
   open False

   let welltyped = WAT.welltyped (fun _loc False -> return False) False.pp
   end
*)

(* module WPackingFT(struct let name_bts = pd.oargs end) = WLAT(WOutputDef.welltyped
   (pd.oargs)) *)

module WLArgs = struct
  module LAT = LogicalArgumentTypes
  module Mu = Mucore

  let rec typ ityp = function
    | Mu.Define (bound, info, lat) -> LAT.Define (bound, info, typ ityp lat)
    | Mu.Resource (bound, info, lat) -> LAT.Resource (bound, info, typ ityp lat)
    | Mu.Constraint (lc, info, lat) -> LAT.Constraint (lc, info, typ ityp lat)
    | Mu.I i -> LAT.I (ityp i)


  let welltyped (i_welltyped : 'i -> 'j m) _kind (at : 'i Mu.arguments_l)
    : 'j Mu.arguments_l m
    =
    let rec aux = function
      | Mu.Define ((s, it), ((loc, _) as info), at) ->
        (* no need to alpha-rename, because context.ml ensures there's no name clashes *)
        let@ it = WT.infer it in
        let@ () = add_l s (T.get_bt it) (loc, lazy (Pp.string "let-var")) in
        let@ at = aux at in
        return (Mu.Define ((s, it), info, at))
      | Mu.Resource ((s, (re, re_oa_spec)), ((loc, _) as info), at) ->
        (* no need to alpha-rename, because context.ml ensures there's no name clashes *)
        let@ re, re_oa_spec = WRS.welltyped (fst info) (re, re_oa_spec) in
        let@ () = add_l s re_oa_spec (loc, lazy (Pp.string "let-var")) in
        let@ at = aux at in
        return (Mu.Resource ((s, (re, re_oa_spec)), info, at))
      | Mu.Constraint (lc, info, at) ->
        let@ lc = WLC.welltyped (fst info) lc in
        let@ at = aux at in
        return (Mu.Constraint (lc, info, at))
      | Mu.I i ->
        let@ i = i_welltyped i in
        return (Mu.I i)
    in
    pure (aux at)
end

module WArgs = struct
  module AT = ArgumentTypes
  module Mu = Mucore

  let rec typ ityp = function
    | Mu.Computational (bound, info, at) -> AT.Computational (bound, info, typ ityp at)
    | Mu.Ghost (bound, info, at) -> AT.Ghost (bound, info, typ ityp at)
    | Mu.L lat -> AT.L (WLArgs.typ ityp lat)


  let welltyped
    : 'i 'j. ('i -> 'j m) -> string -> Loc.t -> 'i Mu.arguments -> 'j Mu.arguments m
    =
    fun (i_welltyped : 'i -> 'j m) kind loc (at : 'i Mu.arguments) ->
    debug 6 (lazy !^__LOC__);
    debug
      12
      (lazy
        (item
           ("checking wf of " ^ kind ^ " at " ^ Loc.to_string loc)
           (CF.Pp_ast.pp_doc_tree
              (Mucore.dtree_of_arguments (fun _i -> Dleaf !^"...") at))));
    let rec aux = function
      | Mu.Computational ((name, bt), info, at) ->
        (* no need to alpha-rename, because context.ml ensures there's no name clashes *)
        let@ bt = WBT.is_bt (fst info) bt in
        let@ () = add_a name bt (fst info, lazy (Sym.pp name)) in
        let@ at = aux at in
        return (Mu.Computational ((name, bt), info, at))
      | Mu.Ghost ((name, bt), info, at) ->
        (* no need to alpha-rename, because context.ml ensures there's no name clashes *)
        let@ bt = WBT.is_bt (fst info) bt in
        let@ () = add_l name bt (fst info, lazy (Sym.pp name)) in
        let@ at = aux at in
        return (Mu.Ghost ((name, bt), info, at))
      | Mu.L at ->
        let@ at = WLArgs.welltyped i_welltyped kind at in
        return (Mu.L at)
    in
    pure (aux at)
end

(* type 'body label_type = 'body Mucore.label_type *)
type 'body label_context = 'body Mucore.label_context

module BaseTyping = struct
  module BT = BaseTypes
  module AT = ArgumentTypes
  open BT

  let check_against_core_bt loc msg2 cbt bt =
    CoreTypeChecks.check_against_core_bt cbt bt
    |> Result.map_error (fun msg ->
      { loc; msg = Generic (msg ^^ Pp.hardline ^^ msg2) [@alert "-deprecated"] })
    |> lift


  module Mu = Mucore

  let rec check_and_bind_pattern bt = function
    | Mu.Pattern (loc, anns, _, p_) ->
      let@ p_ = check_and_bind_pattern_ bt loc p_ in
      return (Mu.Pattern (loc, anns, bt, p_))


  and check_and_bind_pattern_ bt loc = function
    | CaseBase (sym_opt, cbt) ->
      let@ () =
        match sym_opt with
        | Some nm ->
          let@ () =
            check_against_core_bt loc (!^"  checking pattern-var:" ^^^ Sym.pp nm) cbt bt
          in
          add_a nm bt (loc, lazy (Pp.string "pattern-match var"))
        | None ->
          let@ () = check_against_core_bt loc !^"  checking _ pattern-var" cbt bt in
          return ()
      in
      return (Mu.CaseBase (sym_opt, cbt))
    | CaseCtor (ctor, pats) ->
      let get_item_bt bt =
        match BT.is_list_bt bt with
        | Some bt -> return bt
        | None ->
          fail
            { loc;
              msg =
                Generic (Pp.item "list pattern match against" (BT.pp bt))
                [@alert "-deprecated"]
            }
      in
      let@ ctor, pats =
        let open Cerb_frontend.Core in
        match (ctor, pats) with
        | Cnil cbt, [] ->
          let@ _item_bt = get_item_bt bt in
          return (Cnil cbt, [])
        | Cnil _, _ ->
          let type_ = `Other in
          let has = List.length pats in
          fail { loc; msg = Number_arguments { type_; has; expect = 0 } }
        | Ccons, [ p1; p2 ] ->
          let@ item_bt = get_item_bt bt in
          let@ p1 = check_and_bind_pattern item_bt p1 in
          let@ p2 = check_and_bind_pattern bt p2 in
          return (Ccons, [ p1; p2 ])
        | Ccons, _ ->
          let type_ = `Other in
          let has = List.length pats in
          fail { loc; msg = Number_arguments { type_; has; expect = 2 } }
        | Ctuple, pats ->
          let@ bts =
            match BT.is_tuple_bt bt with
            | Some bts when List.length bts == List.length pats -> return bts
            | _ ->
              fail
                { loc;
                  msg =
                    Generic
                      (Pp.item
                         (Int.to_string (List.length pats)
                          ^ "-length tuple pattern match against")
                         (BT.pp bt))
                    [@alert "-deprecated"]
                }
          in
          let@ pats = ListM.map2M check_and_bind_pattern bts pats in
          return (Ctuple, pats)
        | Carray, _ -> assert false
        | Civmax, _ -> assert false
        | Civmin, _ -> assert false
        | Civsizeof, _ -> assert false
        | Civalignof, _ -> assert false
        | CivCOMPL, _ -> assert false
        | CivAND, _ -> assert false
        | CivOR, _ -> assert false
        | CivXOR, _ -> assert false
        | Cspecified, [ pat ] ->
          let@ pat = check_and_bind_pattern bt pat in
          return (Cspecified, [ pat ])
        | Cspecified, _ -> assert false
        | Cunspecified, _ -> assert false
        | Cfvfromint, _ -> assert false
        | Civfromfloat, _ -> assert false
        | CivNULLcap _, _ -> assert false
      in
      return (Mu.CaseCtor (ctor, pats))


  let rec infer_object_value
    : 'TY. Locations.t -> 'TY Mu.object_value -> BT.t Mu.object_value m
    =
    fun loc (OV (_, ov) as ov_original) ->
    let todo () =
      failwith
        ("TODO: WellTyped infer_object_value: "
         ^ Pp.plain
             (CF.Pp_ast.pp_doc_tree (Pp_mucore_ast.PP.dtree_of_object_value ov_original))
        )
    in
    let@ bt, ov =
      match ov with
      | OVinteger iv ->
        if !cnBV then (
          let z = Memory.z_of_ival iv in
          let@ bt = WBT.pick_integer_encoding_type loc z in
          Pp.debug
            2
            (lazy
              (Loc.pp loc
               ^^ colon
               ^^^ !^"no type-annotation for integer literal, picking"
               ^^^ squotes (BT.pp bt)));
          return (bt, Mu.OVinteger iv))
        else
          return (Integer, Mu.OVinteger iv)
      | OVfloating fv -> return (Real, Mu.OVfloating fv)
      | OVpointer pv -> return (Loc (), Mu.OVpointer pv)
      | OVarray xs ->
        let@ _xs = ListM.mapM (infer_loaded_value loc) xs in
        todo ()
      | OVstruct _ -> todo ()
      | OVunion _ -> failwith "todo: OVunion is being changed in Core"
    in
    return (Mu.OV (bt, ov))


  and infer_loaded_value loc = function
    | Mu.LVspecified ov ->
      let@ ov = infer_object_value loc ov in
      return (Mu.LVspecified ov)
    | LVunspecified _ -> assert false


  let rec check_object_value
    : 'TY. Locations.t -> BT.t -> 'TY Mu.object_value -> BT.t Mu.object_value m
    =
    fun loc bt ov ->
    match ov with
    | OV (_, OVinteger iv) ->
      let z = Memory.z_of_ival iv in
      let@ () =
        match bt with
        | Integer -> return ()
        | Bits (sign, n) when BT.fits_range (sign, n) z -> return ()
        | Bits _ ->
          let msg =
            !^"Value " ^^^ Pp.z z ^^^ !^"does not fit expected type" ^^^ BT.pp bt
          in
          fail { loc; msg = Generic msg [@alert "-deprecated"] }
        | _ ->
          fail
            { loc;
              msg = Mismatch { has = !^"bitvector/integer type"; expect = BT.pp bt }
            }
      in
      return (Mu.OV (bt, OVinteger iv))
    | _ ->
      let@ ov = infer_object_value loc ov in
      let@ () = ensure_base_type loc ~expect:bt (Mu.bt_of_object_value ov) in
      return ov


  and check_loaded_value loc bt lv =
    match lv with
    | Mu.LVspecified ov ->
      let@ ov = check_object_value loc bt ov in
      return (Mu.LVspecified ov)
    | LVunspecified _ -> assert false


  let rec infer_value : 'TY. Locations.t -> 'TY Mu.value -> BT.t Mu.value m =
    fun loc (V (_, v)) ->
    let@ bt, v =
      match v with
      | Mu.Vobject ov ->
        let@ ov = infer_object_value loc ov in
        return (Mu.bt_of_object_value ov, Mu.Vobject ov)
      | Mu.Vloaded lv ->
        let@ lv = infer_loaded_value loc lv in
        return (Mu.bt_of_loaded_value lv, Mu.Vloaded lv)
      | Vctype ct ->
        let@ sct =
          match Sctypes.of_ctype ct with
          | None ->
            let err = !^"Unsupported C-type" ^^^ CF.Pp_core_ctype.pp_ctype ct in
            (fail { loc; msg = Generic err } [@alert "-deprecated"])
          | Some ct -> return ct
        in
        let@ () = WCT.is_ct loc sct in
        add_ct sct;
        return (CType, Mu.Vctype ct)
      | Vunit -> return (Unit, Mu.Vunit)
      | Vtrue -> return (Bool, Mu.Vtrue)
      | Vfalse -> return (Bool, Mu.Vfalse)
      | Vlist (item_cbt, vals) ->
        let@ vals = ListM.mapM (infer_value loc) vals in
        let item_bt = Mu.bt_of_value (List.hd vals) in
        return (List item_bt, Mu.Vlist (item_cbt, vals))
      | Vtuple vals ->
        let@ vals = ListM.mapM (infer_value loc) vals in
        let bt = Tuple (List.map Mu.bt_of_value vals) in
        return (bt, Mu.Vtuple vals)
    in
    return (Mu.V (bt, v))


  let check_value : 'TY. Locations.t -> BT.t -> 'TY Mu.value -> BT.t Mu.value m =
    fun loc expect (V (_, v) as orig_v) ->
    match v with
    | Vobject ov ->
      let@ ov = check_object_value loc expect ov in
      return (Mu.V (expect, Vobject ov))
    | Vloaded lv ->
      let@ lv = check_loaded_value loc expect lv in
      return (Mu.V (expect, Vloaded lv))
    | _ ->
      let@ v = infer_value loc orig_v in
      let@ () = ensure_base_type loc ~expect (Mu.bt_of_value v) in
      return v


  let is_integer_annot = function CF.Annot.Avalue (Ainteger ity) -> Some ity | _ -> None

  let integer_annot annots =
    match
      List.sort_uniq
        CF.IntegerType.setElemCompare_integerType
        (List.filter_map is_integer_annot annots)
    with
    | [] -> None
    | [ ity ] -> Some ity
    | _ -> assert false


  let remove_integer_annot annots =
    List.filter (fun a -> Option.is_none (is_integer_annot a)) annots


  let remove_integer_annot_expr (Mu.Expr (loc, annots, bty, e_)) =
    Mu.Expr (loc, remove_integer_annot annots, bty, e_)


  let remove_integer_annot_pexpr (Mu.Pexpr (loc, annots, bty, e_)) =
    Mu.Pexpr (loc, remove_integer_annot annots, bty, e_)


  let rec infer_pexpr : 'TY. 'TY Mu.pexpr -> BT.t Mu.pexpr m =
    fun pe ->
    let open Mu in
    Pp.debug 22 (lazy (Pp.item __FUNCTION__ (Pp_mucore_ast.pp_pexpr pe)));
    let (Pexpr (loc, annots, _, pe_)) = pe in
    match integer_annot annots with
    | Some ity ->
      check_pexpr (Memory.bt_of_sct (Integer ity)) (remove_integer_annot_pexpr pe)
    | _ ->
      let todo () =
        Pp.error loc !^"TODO: WellTyped infer_pexpr" [ Pp_mucore_ast.pp_pexpr pe ];
        failwith "TODO: WellTyped infer_pexpr"
      in
      let@ bty, pe_ =
        match pe_ with
        | PEsym sym ->
          let@ l_elem = get_a sym in
          return (Context.bt_of l_elem, PEsym sym)
        | PEval v ->
          let@ v = infer_value loc v in
          let bt = bt_of_value v in
          return (bt, PEval v)
        | PElet (pat, pe1, pe2) ->
          let@ pe1 = infer_pexpr pe1 in
          pure
            (let@ pat = check_and_bind_pattern (bt_of_pexpr pe1) pat in
             let@ pe2 = infer_pexpr pe2 in
             return (bt_of_pexpr pe2, PElet (pat, pe1, pe2)))
        | PEop (((OpAnd | OpOr) as op), pe1, pe2) ->
          let@ pe1 = check_pexpr Bool pe1 in
          let@ pe2 = check_pexpr Bool pe2 in
          return (Bool, PEop (op, pe1, pe2))
        | PEop (OpEq, pe1, pe2) ->
          let@ pe1 = infer_pexpr pe1 in
          let@ pe2 = check_pexpr (bt_of_pexpr pe1) pe2 in
          return (Bool, PEop (OpEq, pe1, pe2))
        | PEop
            ( (( OpGt | OpGe | OpLt | OpLe | OpAdd | OpSub | OpMul | OpDiv | OpRem_t
               | OpRem_f | OpExp ) as op),
              pe1,
              pe2 ) ->
          let@ pe1 = infer_pexpr pe1 in
          let@ () =
            match Mu.bt_of_pexpr pe1 with
            | Integer -> return ()
            | Bits _ -> return ()
            | has ->
              fail
                { loc;
                  msg = Mismatch { has = BT.pp has; expect = !^"integer or bitvector" }
                }
            (* if !cnBV then *)
            (*   ensure_bits_type loc (Mu.bt_of_pexpr pe1) *)
            (* else *)
            (*   ensure_base_type loc ~expect:Integer (Mu.bt_of_pexpr pe1) *)
          in
          let@ pe2 = check_pexpr (bt_of_pexpr pe1) pe2 in
          let bt =
            match op with OpGt | OpGe | OpLt | OpLe -> Bool | _ -> bt_of_pexpr pe1
          in
          return (bt, PEop (op, pe1, pe2))
        | PEcatch_exceptional_condition (ity, op, pe1, pe2) | PEwrapI (ity, op, pe1, pe2)
          ->
          let@ pe1, pe2 =
            if !cnBV then
              let@ pe1 = infer_pexpr pe1 in
              let@ () = ensure_bits_type (loc_of_pexpr pe1) (bt_of_pexpr pe1) in
              (* Core i-binops are all ('a -> 'a -> 'a), except shifts which promote the
		 rhs *)
              let promotes_rhs = match op with IOpShl | IOpShr -> true | _ -> false in
              let@ pe2 =
                if promotes_rhs then
                  let@ pe2 = infer_pexpr pe2 in
                  let@ () = ensure_bits_type (loc_of_pexpr pe2) (bt_of_pexpr pe2) in
                  return pe2
                else
                  check_pexpr (bt_of_pexpr pe1) pe2
              in
              return (pe1, pe2)
            else
              let@ pe1 = check_pexpr Integer pe1 in
              let@ pe2 = check_pexpr Integer pe2 in
              return (pe1, pe2)
          in
          let pe_ =
            match pe_ with
            | PEcatch_exceptional_condition _ ->
              PEcatch_exceptional_condition (ity, op, pe1, pe2)
            | PEwrapI _ -> PEwrapI (ity, op, pe1, pe2)
            | _ -> assert false
          in
          return (Memory.bt_of_sct (Integer ity), pe_)
        | PEif (c_pe, pe1, pe2) ->
          let@ c_pe = check_pexpr Bool c_pe in
          let@ bt, pe1, pe2 =
            if is_undef_or_error_pexpr pe1 then
              let@ pe2 = infer_pexpr pe2 in
              let bt = bt_of_pexpr pe2 in
              let@ pe1 = check_pexpr bt pe1 in
              return (bt, pe1, pe2)
            else
              let@ pe1 = infer_pexpr pe1 in
              let bt = bt_of_pexpr pe1 in
              let@ pe2 = check_pexpr bt pe2 in
              return (bt, pe1, pe2)
          in
          return (bt, PEif (c_pe, pe1, pe2))
        | PEarray_shift (pe1, ct, pe2) ->
          let@ () = WCT.is_ct loc ct in
          let@ pe1 = check_pexpr (Loc ()) pe1 in
          let@ pe2 =
            if !cnBV then
              let@ pe2 = infer_pexpr pe2 in
              let@ () = ensure_bits_type (loc_of_pexpr pe2) (bt_of_pexpr pe2) in
              return pe2
            else
              check_pexpr Integer pe2
          in
          return (Loc (), PEarray_shift (pe1, ct, pe2))
        | PEmember_shift (pe, tag, member) ->
          let@ pe = check_pexpr (Loc ()) pe in
          let@ su = get_struct_or_union_decl loc tag in
          let@ _ty =
            match su with
            | `Struct _decl -> get_struct_member_type ~fam_permitted:true loc tag member
            | `Union _decl -> get_union_member_type loc tag member
          in
          return (Loc (), PEmember_shift (pe, tag, member))
        | PEcall
            (Sym (Symbol (_, _, SD_Id ("conv_int" | "conv_loaded_int"))), [ ct_pe; pe ])
        | PEconv_int (ct_pe, pe) ->
          let@ ct_pe, sct = check_pexpr_good_ctype_const ct_pe in
          let () = match sct with Sctypes.Integer _ -> () | _ -> assert false in
          let@ pe =
            if !cnBV then
              let@ pe = infer_pexpr pe in
              let@ () = ensure_bits_type loc (Mu.bt_of_pexpr pe) in
              return pe
            else
              check_pexpr Integer pe
          in
          let rbt = Memory.bt_of_sct sct in
          let pe_ =
            match pe_ with
            | PEcall (f, _) -> PEcall (f, [ ct_pe; pe ])
            | PEconv_int _ -> PEconv_int (ct_pe, pe)
            | _ -> assert false
          in
          return (rbt, pe_)
        | PEcall (Sym (Symbol (_, _, SD_Id ("conv_int" | "conv_loaded_int"))), pes) ->
          let has = List.length pes in
          fail { loc; msg = Number_arguments { type_ = `Other; has; expect = 2 } }
        | PEnot pe ->
          let@ pe = check_pexpr Bool pe in
          return (Bool, PEnot pe)
        | PEmemop (ByteFromInt, pe) ->
          let@ pe =
            if !cnBV then
              let@ pe = infer_pexpr pe in
              let@ () = ensure_bits_type loc (bt_of_pexpr pe) in
              return pe
            else
              check_pexpr Integer pe
          in
          return (Option MemByte, PEmemop (ByteFromInt, pe))
        | PEmemop (IntFromByte, pe) ->
          let@ pe = infer_pexpr pe in
          let@ () = ensure_base_type loc ~expect:(Option MemByte) (bt_of_pexpr pe) in
          let rbt = if !cnBV then Bits (Unsigned, 8) else Integer in
          return (rbt, PEmemop (IntFromByte, pe))
        | PEmemop (_, _) -> assert false
        | PEctor (ctor, pes) -> infer_ctor ctor pes pe
        | PEcfunction pe ->
          let@ pe = check_pexpr (Loc ()) pe in
          return (Tuple [ CType; List CType; Bool; Bool ], PEcfunction pe)
        | PEstruct (nm, nm_pes) ->
          let@ layout = get_struct_decl loc nm in
          let decl_members, _fam = Memory.struct_member_types layout in
          let@ () = correct_members loc decl_members nm_pes in
          let@ nm_pes =
            ListM.mapM
              (fun (member, pe) ->
                 let@ mct = get_struct_member_type ~fam_permitted:false loc nm member in
                 let@ pe = check_pexpr (Memory.bt_of_sct mct) pe in
                 return (member, pe))
              nm_pes
          in
          return (Struct nm, PEstruct (nm, nm_pes))
        | PEcall
            ((Sym (Symbol (_, _, SD_Id "is_representable_integer")) as f), [ pe; pe_ct ])
          ->
          let@ pe =
            if !cnBV then
              let@ pe = infer_pexpr pe in
              let@ () = ensure_bits_type loc (bt_of_pexpr pe) in
              return pe
            else
              check_pexpr Integer pe
          in
          let@ pe_ct = check_pexpr CType pe_ct in
          return (Bool, PEcall (f, [ pe; pe_ct ]))
        | PEcall (Sym (Symbol (_, _, SD_Id "is_representable_integer")), pes) ->
          let has = List.length pes in
          fail { loc; msg = Number_arguments { type_ = `Other; has; expect = 2 } }
        | PEcall (f, pes) ->
          (match (f, pes) with
           | Sym (Symbol (_, _, SD_Id "ctype_width")), _ ->
             Pp.debug 10 (lazy (item "untypeable" (Pp_mucore_ast.pp_pexpr pe)));
             let err = !^"untypeable expression" in
             fail { loc; msg = Generic err [@alert "-deprecated"] }
           | Sym (Symbol (_, _, SD_Id "params_length")), [ e ] ->
             let@ e = check_pexpr (List CType) e in
             return (Integer, PEcall (f, [ e ]))
           | Sym (Symbol (_, _, SD_Id "params_length")), _ ->
             let has = List.length pes in
             fail { loc; msg = Number_arguments { type_ = `Other; has; expect = 1 } }
           | Sym (Symbol (_, _, SD_Id "params_nth")), [ e1; e2 ] ->
             let@ e1 = check_pexpr (List CType) e1 in
             let@ e2 = check_pexpr Integer e2 in
             return (CType, PEcall (f, [ e1; e2 ]))
           | Sym (Symbol (_, _, SD_Id "params_nth")), _ ->
             let has = List.length pes in
             fail { loc; msg = Number_arguments { type_ = `Other; has; expect = 2 } }
           | _ ->
             fail
               { loc; msg = Generic !^"Unsupported Core standard library function" }
             [@alert "-deprecated"])
        | PEare_compatible (pe1, pe2) ->
          let@ pe1 = check_pexpr CType pe1 in
          let@ pe2 = check_pexpr CType pe2 in
          return (BT.Bool, PEare_compatible (pe1, pe2))
        | PEconstrained _ -> todo ()
        | PEunion (_tag, _member, _pe) ->
          failwith "todo: PEunion is being changed in Core"
        | PEmemberof (tag, member, pe) ->
          let@ su = get_struct_or_union_decl loc tag in
          let@ pe_bt, member_bt =
            match su with
            | `Struct _sd ->
              let@ member_ct =
                get_struct_member_type ~fam_permitted:false loc tag member
              in
              return (Struct tag, Memory.bt_of_sct member_ct)
            | `Union _ud ->
              let@ member_ct = get_union_member_type loc tag member in
              return (Memory.bt_of_sct (Union tag), Memory.bt_of_sct member_ct)
          in
          let@ pe = check_pexpr pe_bt pe in
          return (member_bt, PEmemberof (tag, member, pe))
        (* reaching these cases should be prevented by the `is_unreachable` used in
           inferring types of PEif *)
        | PEerror (_, _) -> todo ()
        | PEundef (loc, ub) ->
          (* In the absence of polymorphism, arbitrarily use Unit *)
          return (Unit, PEundef (loc, ub))
      in
      return (Pexpr (loc, annots, bty, pe_))


  and check_pexpr_good_ctype_const pe =
    let@ pe = check_pexpr CType pe in
    let ct = Option.get (Mu.is_ctype_const pe) in
    let sct = Option.get (Sctypes.of_ctype ct) in
    let@ () = WCT.is_ct (Mu.loc_of_pexpr pe) sct in
    return (pe, sct)


  and check_pexpr (expect : BT.t) expr =
    let (Pexpr (loc, annots, _, pe_)) = expr in
    let@ () =
      match integer_annot annots with
      | Some ity -> ensure_base_type loc ~expect (Memory.bt_of_sct (Integer ity))
      | _ -> return ()
    in
    let annot bt pe_ = Mu.Pexpr (loc, annots, bt, pe_) in
    match pe_ with
    | PEundef (a, b) -> return (annot expect (Mu.PEundef (a, b)))
    | PEerror (err, pe) ->
      let@ pe = infer_pexpr pe in
      return (annot expect (Mu.PEerror (err, pe)))
    | PEval v ->
      let@ v = check_value loc expect v in
      return (annot expect (Mu.PEval v))
    | PEcall ((Sym (Symbol (_, _, SD_Id "ctype_width")) as f), [ pe ]) ->
      let@ pe, _sct = check_pexpr_good_ctype_const pe in
      let@ () =
        if !cnBV then
          ensure_bits_type loc expect
        else
          ensure_base_type loc ~expect Integer
      in
      return (annot expect (Mu.PEcall (f, [ pe ])))
    | PEcall (Sym (Symbol (_, _, SD_Id "ctype_width")), pes) ->
      let has = List.length pes in
      fail { loc; msg = Number_arguments { type_ = `Other; has; expect = 1 } }
    | PEctor (ctor, pes) ->
      let@ e = check_ctor expect ctor pes expr in
      return (annot expect e)
    | _ ->
      let@ expr = infer_pexpr expr in
      (match Mu.bt_of_pexpr expr with
       | Integer when !cnBV ->
         Pp.debug
           1
           (lazy (Pp.item "warning: inferred integer bt" (Pp_mucore_ast.pp_pexpr expr)))
       | _ -> ());
      let@ () = ensure_base_type (Mu.loc_of_pexpr expr) ~expect (Mu.bt_of_pexpr expr) in
      return expr


  and infer_ctor ctor pes orig_pe =
    let open Mu in
    let loc = loc_of_pexpr orig_pe in
    let@ pes = ListM.mapM infer_pexpr pes in
    let missing_annotation () =
      fail
        { loc;
          msg =
            Generic !^"Could not infer bit-vector type of expression."
            [@alert "-deprecated"]
        }
    in
    let@ bt =
      match (ctor, pes) with
      | Cnil _, _ -> failwith "todo"
      | Ccons, [ x; xs ] ->
        let ibt = bt_of_pexpr x in
        let@ () = ensure_base_type loc ~expect:(List ibt) (bt_of_pexpr xs) in
        return (bt_of_pexpr xs)
      | Ccons, _ ->
        let type_ = `Other in
        let has = List.length pes in
        fail { loc; msg = Number_arguments { type_; has; expect = 2 } }
      | Ctuple, _ -> return (BT.Tuple (List.map bt_of_pexpr pes))
      | Carray, _ ->
        let ibt = bt_of_pexpr (List.hd pes) in
        let@ () =
          ListM.iterM (fun pe -> ensure_base_type loc ~expect:ibt (bt_of_pexpr pe)) pes
        in
        let abt = if !cnBV then Memory.uintptr_bt else Integer in
        return (Map (abt, ibt))
      | (Civmax | Civmin), [ e ] ->
        let@ () = ensure_base_type loc ~expect:CType (bt_of_pexpr e) in
        let ct = Option.get (Mu.is_ctype_const e) in
        let sct = Option.get (Sctypes.of_ctype ct) in
        let@ () = WCT.is_ct loc sct in
        let () = match sct with Integer _ -> () | _ -> assert false in
        let rbt = Memory.bt_of_sct sct in
        return rbt
      | (Civmax | Civmin), _ ->
        let type_ = `Other in
        let has = List.length pes in
        fail { loc; msg = Number_arguments { type_; has; expect = 1 } }
      | Civsizeof, [ e ] ->
        let@ () = ensure_base_type loc ~expect:CType (bt_of_pexpr e) in
        return Memory.size_bt
      | Civsizeof, _ ->
        let type_ = `Other in
        let has = List.length pes in
        fail { loc; msg = Number_arguments { type_; has; expect = 1 } }
      | Civalignof, [ e ] ->
        let@ () = ensure_base_type loc ~expect:CType (bt_of_pexpr e) in
        if !cnBV then
          let@ expect = missing_annotation () in
          let@ () = ensure_bits_type loc expect in
          return expect
        else
          return Integer
      | Civalignof, _ ->
        let type_ = `Other in
        let has = List.length pes in
        fail { loc; msg = Number_arguments { type_; has; expect = 1 } }
      | CivCOMPL, [ e1; e2 ] ->
        let@ () = ensure_base_type loc ~expect:CType (bt_of_pexpr e1) in
        let ct = Option.get (is_ctype_const e1) in
        let sct = Option.get (Sctypes.of_ctype ct) in
        let@ () = WCT.is_ct loc sct in
        let rbt = Memory.bt_of_sct sct in
        let@ () = ensure_base_type loc ~expect:rbt (bt_of_pexpr e2) in
        let@ () =
          if !cnBV then
            ensure_bits_type loc rbt
          else
            ensure_base_type loc ~expect:Integer rbt
        in
        return rbt
      | CivCOMPL, _ ->
        let type_ = `Other in
        let has = List.length pes in
        fail { loc; msg = Number_arguments { type_; has; expect = 2 } }
      | (CivAND | CivOR | CivXOR), [ e1; e2; e3 ] ->
        let@ () = ensure_base_type loc ~expect:CType (bt_of_pexpr e1) in
        let ct = Option.get (is_ctype_const e1) in
        let sct = Option.get (Sctypes.of_ctype ct) in
        let@ () = WCT.is_ct loc sct in
        let rbt = Memory.bt_of_sct sct in
        let@ () = ensure_base_type loc ~expect:rbt (bt_of_pexpr e2) in
        let@ () = ensure_base_type loc ~expect:rbt (bt_of_pexpr e3) in
        let@ () =
          if !cnBV then
            ensure_bits_type loc rbt
          else
            ensure_base_type loc ~expect:Integer rbt
        in
        return rbt
      | (CivAND | CivOR | CivXOR), _ ->
        let type_ = `Other in
        let has = List.length pes in
        fail { loc; msg = Number_arguments { type_; has; expect = 3 } }
      | Cspecified, [ p ] -> return (Mu.bt_of_pexpr p)
      | Cspecified, _ -> assert false
      | _ -> assert false
    in
    return (bt, PEctor (ctor, pes))


  and check_ctor (expect : BT.t) ctor pes orig_pe =
    let open Mu in
    let loc = loc_of_pexpr orig_pe in
    let expect_list_bt () =
      match expect with
      | List item_bt -> return item_bt
      | _ ->
        let msg = Mismatch { has = !^"list"; expect = BT.pp expect } in
        fail { loc; msg }
    in
    let expect_tuple_bt () =
      match expect with
      | Tuple item_bts -> return item_bts
      | _ ->
        let msg = Mismatch { has = !^"tuple"; expect = BT.pp expect } in
        fail { loc; msg }
    in
    let expect_map_bt () =
      match expect with
      | Map (index_bt, item_bt) -> return (index_bt, item_bt)
      | _ ->
        let msg = Mismatch { has = !^"array/map"; expect = BT.pp expect } in
        fail { loc; msg }
    in
    match (ctor, pes) with
    | Cnil _, _ -> failwith "todo"
    | Ccons, [ x; xs ] ->
      let@ item_bt = expect_list_bt () in
      let@ x = check_pexpr item_bt x in
      let@ xs = check_pexpr (List item_bt) xs in
      return (PEctor (ctor, [ x; xs ]))
    | Ccons, _ ->
      let type_ = `Other in
      let has = List.length pes in
      fail { loc; msg = Number_arguments { type_; has; expect = 2 } }
    | Ctuple, _ ->
      let@ item_bts = expect_tuple_bt () in
      let@ () =
        let expected = List.length item_bts in
        let have = List.length pes in
        if expected = have then
          return ()
        else (
          let msg =
            !^"Expected tuple with"
            ^^^ Pp.int expected
            ^^^ !^"components"
            ^^ comma
            ^^^ !^"found tuple with"
            ^^^ Pp.int have
            ^^^ !^"components"
            ^^ dot
          in
          (fail { loc; msg = Generic msg } [@alert "-deprecated"]))
      in
      let@ pes = ListM.map2M check_pexpr item_bts pes in
      return (PEctor (ctor, pes))
    | Carray, _ ->
      let@ index_bt, item_bt = expect_map_bt () in
      let@ () =
        if !cnBV then
          ensure_bits_type loc index_bt
        else
          ensure_base_type loc ~expect:Integer index_bt
      in
      let@ pes = ListM.mapM (check_pexpr item_bt) pes in
      return (PEctor (ctor, pes))
    | (Civmax | Civmin), [ e ] ->
      let@ e = check_pexpr CType e in
      let ct = Option.get (Mu.is_ctype_const e) in
      let sct = Option.get (Sctypes.of_ctype ct) in
      let@ () = WCT.is_ct loc sct in
      let rbt = Memory.bt_of_sct sct in
      let@ () =
        if !cnBV then
          ensure_bits_type loc rbt
        else
          ensure_base_type loc ~expect:Integer rbt
      in
      let@ () = ensure_base_type loc ~expect rbt in
      return (PEctor (ctor, [ e ]))
    | (Civmax | Civmin), _ ->
      let type_ = `Other in
      let has = List.length pes in
      fail { loc; msg = Number_arguments { type_; has; expect = 1 } }
    | Civsizeof, [ e ] ->
      let@ e = check_pexpr CType e in
      (* TODO: check z fits range, also elsewhere *)
      let@ () = ensure_base_type loc ~expect Memory.size_bt in
      return (PEctor (ctor, [ e ]))
    | Civsizeof, _ ->
      let type_ = `Other in
      let has = List.length pes in
      fail { loc; msg = Number_arguments { type_; has; expect = 1 } }
    | Civalignof, [ e ] ->
      let@ e = check_pexpr CType e in
      (* TODO: check z fits range, also elsewhere *)
      let@ () =
        if !cnBV then
          ensure_bits_type loc expect
        else
          ensure_base_type loc ~expect Integer
      in
      return (PEctor (ctor, [ e ]))
    | Civalignof, _ ->
      let type_ = `Other in
      let has = List.length pes in
      fail { loc; msg = Number_arguments { type_; has; expect = 1 } }
    | CivCOMPL, [ e1; e2 ] ->
      let@ e1 = check_pexpr CType e1 in
      let ct = Option.get (is_ctype_const e1) in
      let sct = Option.get (Sctypes.of_ctype ct) in
      let@ () = WCT.is_ct loc sct in
      let rbt = Memory.bt_of_sct sct in
      let@ e2 = check_pexpr rbt e2 in
      let@ () =
        if !cnBV then
          ensure_bits_type loc rbt
        else
          ensure_base_type loc ~expect:Integer rbt
      in
      let@ () = ensure_base_type loc ~expect rbt in
      return (PEctor (ctor, [ e1; e2 ]))
    | CivCOMPL, _ ->
      let type_ = `Other in
      let has = List.length pes in
      fail { loc; msg = Number_arguments { type_; has; expect = 2 } }
    | (CivAND | CivOR | CivXOR), [ e1; e2; e3 ] ->
      let@ e1 = check_pexpr CType e1 in
      let ct = Option.get (is_ctype_const e1) in
      let sct = Option.get (Sctypes.of_ctype ct) in
      let@ () = WCT.is_ct loc sct in
      let rbt = Memory.bt_of_sct sct in
      let@ e2 = check_pexpr rbt e2 in
      let@ e3 = check_pexpr rbt e3 in
      let@ () =
        if !cnBV then
          ensure_bits_type loc rbt
        else
          ensure_base_type loc ~expect:Integer rbt
      in
      let@ () = ensure_base_type loc ~expect rbt in
      return (PEctor (ctor, [ e1; e2; e3 ]))
    | (CivAND | CivOR | CivXOR), _ ->
      let type_ = `Other in
      let has = List.length pes in
      fail { loc; msg = Number_arguments { type_; has; expect = 3 } }
    | Cspecified, [ p ] ->
      let@ p = check_pexpr expect p in
      return (PEctor (ctor, [ p ]))
    | Cspecified, _ -> assert false
    | _ -> assert false


  let check_cn_statement ?(warn = true) loc stmt =
    let open Cnstatement in
    Pp.debug 22 (lazy (Pp.item __FUNCTION__ (CF.Pp_ast.pp_doc_tree (dtree stmt))));
    match stmt with
    | Pack_unpack (pack_unpack, Predicate pt) ->
      let@ p_pt = WReq.welltyped loc (P pt) in
      let[@warning "-8"] (Req.P pt) = p_pt in
      let@ () =
        match pt.name with
        | Owned _ ->
          fail
            { loc;
              msg = Generic !^"Cannot use `un/pack` with RW or W" [@alert "-deprecated"]
            }
        | PName n when Sym.equal n Alloc.Predicate.sym ->
          fail
            { loc;
              msg = Generic !^"Cannot use `un/pack` with Alloc" [@alert "-deprecated"]
            }
        | _ -> return ()
      in
      return (Pack_unpack (pack_unpack, Predicate pt))
    | Pack_unpack (pack_unpack, PredicateName pn) ->
      let@ _def =
        match pn with
        | Owned _ ->
          fail
            { loc;
              msg = Generic !^"Cannot use `un/pack` with RW or W" [@alert "-deprecated"]
            }
        | PName n when Sym.equal n Alloc.Predicate.sym ->
          fail
            { loc;
              msg = Generic !^"Cannot use `un/pack` with Alloc" [@alert "-deprecated"]
            }
        | PName n -> get_resource_predicate_def loc n
      in
      return (Pack_unpack (pack_unpack, PredicateName pn))
    | Derive_constraints preds ->
      let@ preds =
        ListM.mapM
          (function
            | Predicate pred ->
              let@ p_pred = WReq.welltyped loc (P pred) in
              let[@warning "-8"] (Req.P pred) = p_pred in
              return (Predicate pred)
            | PredicateName pn ->
              let@ () =
                match pn with
                | Owned (ct, _) -> WCT.is_ct loc ct
                | PName pn ->
                  let@ _def = get_resource_predicate_def loc pn in
                  return ()
              in
              return (PredicateName pn))
          preds
      in
      return (Derive_constraints preds)
    | To_from_bytes (to_from, pt) ->
      let@ pt = WReq.welltyped loc (P pt) in
      let[@warning "-8"] (Req.P pt) = pt in
      let@ () =
        match pt.name with
        | Owned (ct, init) ->
          let ctxt = match init with Init -> `RW | Uninit -> `W in
          err_if_ct_void loc ctxt ct
        | PName _ -> return ()
      in
      return (To_from_bytes (to_from, pt))
    | Have lc ->
      let@ lc = WLC.welltyped loc lc in
      return (Have lc)
    | Instantiate (to_instantiate, it) ->
      let@ () =
        match to_instantiate with
        | I_Function f ->
          let@ _ = get_logical_function_def loc f in
          return ()
        | I_Good ct -> WCT.is_ct loc ct
        | I_Everything -> return ()
      in
      let@ it = WT.infer it in
      return (Instantiate (to_instantiate, it))
    | Extract (attrs, to_extract, its) ->
      let@ () =
        match to_extract with
        | E_Pred (CN_owned None) -> return ()
        | E_Pred (CN_owned (Some ct)) -> WCT.is_ct loc ct
        | E_Pred (CN_block None) -> return ()
        | E_Pred (CN_block (Some ct)) -> WCT.is_ct loc ct
        | E_Pred (CN_named p) ->
          let@ _ = get_resource_predicate_def loc p in
          return ()
        | E_Everything -> return ()
      in
      let@ its = ListM.mapM WT.infer its in
      if warn then
        List.iter
          (fun it ->
             warn_when_not_quantifier_bt "focus" (T.get_loc it) (T.get_bt it) (T.pp it))
          its;
      return (Extract (attrs, to_extract, its))
    | Unfold (f, its) ->
      let@ def = get_logical_function_def loc f in
      if Definition.Function.is_recursive def then
        ()
      else
        Pp.warn loc (Pp.item "unfold of function not marked [rec] (no effect)" (Sym.pp f));
      let@ () =
        ensure_same_argument_number
          loc
          `Other
          (List.length its)
          ~expect:(List.length def.args)
      in
      let@ its = ListM.map2M (fun (_, bt) it -> WT.check loc bt it) def.args its in
      return (Unfold (f, its))
    | Apply (l, its) ->
      let@ _lemma_loc, lemma_typ = get_lemma loc l in
      let@ its =
        let wrong_number_arguments () =
          let has = List.length its in
          let expect = AT.count_ghost lemma_typ in
          fail { loc; msg = Number_arguments { type_ = `Ghost; has; expect } }
        in
        let rec check_args lemma_typ its =
          match (lemma_typ, its) with
          | AT.Ghost ((_s, bt), _info, lemma_typ'), it :: its' ->
            let@ it = WT.check loc bt it in
            let@ its' = check_args lemma_typ' its' in
            return (it :: its')
          | AT.Computational _, _ -> failwith "unexpected computational argument in lemma"
          | AT.L _, [] -> return []
          | AT.Ghost _, [] | AT.L _, _ :: _ -> wrong_number_arguments ()
        in
        check_args lemma_typ its
      in
      return (Apply (l, its))
    | Assert lc ->
      let@ lc = WLC.welltyped loc lc in
      return (Assert lc)
    | Inline fs ->
      let@ _ = ListM.mapM (get_fun_decl loc) fs in
      return (Inline fs)
    | Print it ->
      let@ it = WT.infer it in
      return (Print it)
    | Split_case lc ->
      let@ lc = WLC.welltyped loc lc in
      return (Split_case lc)


  let check_cnprog f p =
    let open Cnprog in
    let rec aux = function
      | Let (loc, (s, { ct; pointer }), p') ->
        let@ () = WCT.is_ct loc ct in
        let@ pointer = WT.check loc (Loc ()) pointer in
        let@ () = add_l s (Memory.bt_of_sct ct) (loc, lazy (Sym.pp s)) in
        let@ p' = aux p' in
        return (Let (loc, (s, { ct; pointer }), p'))
      | Pure (loc, x) ->
        let@ x = f loc x in
        return (Pure (loc, x))
    in
    pure (aux p)


  let signed_int_ty = Memory.bt_of_sct Sctypes.(Integer (Signed Int_))

  let rec infer_expr : 'body 'TY. 'body label_context -> 'TY Mu.expr -> BT.t Mu.expr m =
    fun label_context e ->
    let open Mu in
    Pp.debug 22 (lazy (Pp.item __FUNCTION__ (Pp_mucore_ast.pp_expr e)));
    let (Expr (loc, annots, _, e_)) = e in
    match integer_annot annots with
    | Some ity ->
      check_expr
        label_context
        (Memory.bt_of_sct (Integer ity))
        (remove_integer_annot_expr e)
    | _ ->
      let todo () =
        Pp.error loc !^"TODO: WellTyped infer_expr" [ Pp_mucore_ast.pp_expr e ];
        failwith "TODO: WellTyped infer_expr"
      in
      let@ bty, e_ =
        match e_ with
        | Epure pe ->
          let@ pe = infer_pexpr pe in
          return (bt_of_pexpr pe, Epure pe)
        | Ememop (((PtrEq | PtrNe | PtrLt | PtrGt | PtrLe | PtrGe) as memop), [ pe1; pe2 ])
          ->
          let@ pe1 = check_pexpr (Loc ()) pe1 in
          let@ pe2 = check_pexpr (Loc ()) pe2 in
          return (Bool, Ememop (memop, [ pe1; pe2 ]))
        | Ememop (Ptrdiff, [ pe_ct; pe1; pe2 ]) ->
          let@ pe_ct, _ct = check_pexpr_good_ctype_const pe_ct in
          let@ pe1 = check_pexpr (Loc ()) pe1 in
          let@ pe2 = check_pexpr (Loc ()) pe2 in
          let bty = Memory.bt_of_sct (Integer Ptrdiff_t) in
          return (bty, Ememop (Ptrdiff, [ pe_ct; pe1; pe2 ]))
        | Ememop (IntFromPtr, [ pe_from_ct; pe_to_ct; pe ]) ->
          let@ pe_from_ct, _from_ct = check_pexpr_good_ctype_const pe_from_ct in
          let@ pe_to_ct, to_ct = check_pexpr_good_ctype_const pe_to_ct in
          let () = match to_ct with Integer _ -> () | _ -> assert false in
          let@ pe = check_pexpr (Loc ()) pe in
          let bty = Memory.bt_of_sct to_ct in
          return (bty, Ememop (IntFromPtr, [ pe_from_ct; pe_to_ct; pe ]))
        | Ememop (PtrFromInt, [ pe_from_ct; pe_to_ct; pe ]) ->
          let@ pe_from_ct, from_ct = check_pexpr_good_ctype_const pe_from_ct in
          let@ pe_to_ct, _to_ct = check_pexpr_good_ctype_const pe_to_ct in
          let () = match from_ct with Integer _ -> () | _ -> assert false in
          let from_bt = Memory.bt_of_sct from_ct in
          let@ pe = check_pexpr from_bt pe in
          return (Loc (), Ememop (PtrFromInt, [ pe_from_ct; pe_to_ct; pe ]))
        | Ememop (PtrValidForDeref, [ pe_ct; pe ]) ->
          let@ pe_ct, _ = check_pexpr_good_ctype_const pe_ct in
          let@ pe = check_pexpr (Loc ()) pe in
          return (Bool, Ememop (PtrValidForDeref, [ pe_ct; pe ]))
        | Ememop (PtrWellAligned, [ pe_ct; pe ]) ->
          let@ pe_ct, _ = check_pexpr_good_ctype_const pe_ct in
          let@ pe = check_pexpr (Loc ()) pe in
          return (Bool, Ememop (PtrWellAligned, [ pe_ct; pe ]))
        | Ememop (PtrArrayShift, [ pe1; pe_ct; pe2 ]) ->
          let@ pe_ct, _ = check_pexpr_good_ctype_const pe_ct in
          let@ pe1 = check_pexpr (Loc ()) pe1 in
          let@ pe2 =
            if !cnBV then
              let@ pe2 = infer_pexpr pe2 in
              let@ () = ensure_bits_type (loc_of_pexpr pe2) (bt_of_pexpr pe2) in
              return pe2
            else
              check_pexpr Integer pe2
          in
          return (Loc (), Ememop (PtrArrayShift, [ pe1; pe_ct; pe2 ]))
        | Ememop (PtrMemberShift _, _) -> todo ()
        | Ememop (Memcpy, _) (* (asym 'bty * asym 'bty * asym 'bty) *) -> todo ()
        | Ememop (Memcmp, _) (* (asym 'bty * asym 'bty * asym 'bty) *) -> todo ()
        | Ememop (Realloc, _) (* (asym 'bty * asym 'bty * asym 'bty) *) -> todo ()
        | Ememop (Va_start, _) (* (asym 'bty * asym 'bty) *) -> todo ()
        | Ememop (Va_copy, _) (* (asym 'bty) *) -> todo ()
        | Ememop (Va_arg, _) (* (asym 'bty * actype 'bty) *) -> todo ()
        | Ememop (Va_end, _) (* (asym 'bty) *) -> todo ()
        | Ememop (Copy_alloc_id, [ pe1; pe2 ]) ->
          let@ pe1 = check_pexpr Memory.uintptr_bt pe1 in
          let@ pe2 = check_pexpr BT.(Loc ()) pe2 in
          return (Loc (), Ememop (Copy_alloc_id, [ pe1; pe2 ]))
        | Ememop (CHERI_intrinsic _, _) -> todo ()
        | Ememop _ -> assert false
        | Eaction (Paction (pol, Action (aloc, action_))) ->
          let@ bTy, action_ =
            match action_ with
            | Create (pe, act, prefix) ->
              let@ () = WCT.is_ct act.loc act.ct in
              let@ pe = check_pexpr signed_int_ty pe in
              (* let@ () = ensure_bits_type (loc_of_pexpr pe) (bt_of_pexpr pe) in *)
              return (Loc (), Create (pe, act, prefix))
            | Kill (k, pe) ->
              let@ () =
                match k with Dynamic -> return () | Static ct -> WCT.is_ct loc ct
              in
              let@ pe = check_pexpr (Loc ()) pe in
              return (Unit, Kill (k, pe))
            | Store (is_locking, act, p_pe, v_pe, mo) ->
              let@ () = WCT.is_ct act.loc act.ct in
              let@ p_pe = check_pexpr (Loc ()) p_pe in
              let@ v_pe = check_pexpr (Memory.bt_of_sct act.ct) v_pe in
              return (Unit, Store (is_locking, act, p_pe, v_pe, mo))
            | Load (act, p_pe, mo) ->
              let@ () = WCT.is_ct act.loc act.ct in
              let@ p_pe = check_pexpr (Loc ()) p_pe in
              return (Memory.bt_of_sct act.ct, Load (act, p_pe, mo))
            | _ -> todo ()
          in
          return (bTy, Eaction (Paction (pol, Action (aloc, action_))))
        | Eskip -> return (Unit, Eskip)
        | Eproc (name, es) ->
          (match (name, es) with
           | Impl (BuiltinFunction ("ctz" | "generic_ffs")), [ pe ] ->
             let@ pe =
               if !cnBV then
                 let@ pe = infer_pexpr pe in
                 let@ () = ensure_bits_type (loc_of_pexpr pe) (bt_of_pexpr pe) in
                 return pe
               else
                 check_pexpr Integer pe
             in
             return (bt_of_pexpr pe, Eproc (name, [ pe ]))
           | Impl (BuiltinFunction ("ctz" | "generic_ffs")), _ ->
             let has = List.length es in
             fail { loc; msg = Number_arguments { type_ = `Other; has; expect = 1 } }
           | _ ->
             fail
               { loc; msg = Generic !^"Unsupported Core procedure" }
             [@alert "-deprecated"])
        | Eccall (act, f_pe, pes, gargs_opt) ->
          let@ () = WCT.is_ct act.loc act.ct in
          let@ ret_ct, arg_cts =
            match act.ct with
            | Sctypes.(Pointer (Function (ret_v_ct, arg_r_cts, is_variadic))) ->
              if is_variadic then
                fail
                  { loc; msg = Generic !^"Unsupported variadic function" }
                [@alert "-deprecated"]
              else
                return (snd ret_v_ct, List.map fst arg_r_cts)
            | _ ->
              fail
                { loc;
                  msg =
                    Generic
                      (Pp.item "not a function pointer at call-site" (Sctypes.pp act.ct))
                    [@alert "-deprecated"]
                }
          in
          List.iter add_ct (ret_ct :: arg_cts);
          let@ f_pe = check_pexpr (Loc ()) f_pe in
          (* TODO: we'd have to check the arguments against the function type, but we
             can't when f_pe is dynamic *)
          let arg_bt_specs = List.map (fun ct -> Memory.bt_of_sct ct) arg_cts in
          let@ pes = ListM.map2M check_pexpr arg_bt_specs pes in
          let its = match gargs_opt with None -> [] | Some (_, its) -> its in
          let@ its = ListM.mapM (check_cnprog (fun _ it -> WT.infer it)) its in
          let gargs_opt = Option.map (fun (ghost_loc, _) -> (ghost_loc, its)) gargs_opt in
          return (Memory.bt_of_sct ret_ct, Eccall (act, f_pe, pes, gargs_opt))
        | Eif (c_pe, e1, e2) ->
          let@ c_pe = check_pexpr Bool c_pe in
          let@ bt, e1, e2 =
            if is_undef_or_error_expr e1 then
              let@ e2 = infer_expr label_context e2 in
              let bt = bt_of_expr e2 in
              let@ e1 = check_expr label_context bt e1 in
              return (bt, e1, e2)
            else
              let@ e1 = infer_expr label_context e1 in
              let bt = bt_of_expr e1 in
              let@ e2 = check_expr label_context bt e2 in
              return (bt, e1, e2)
          in
          return (bt, Eif (c_pe, e1, e2))
        | Ebound e ->
          let@ e = infer_expr label_context e in
          return (bt_of_expr e, Ebound e)
        | Elet (pat, pe, e) ->
          let@ pe = infer_pexpr pe in
          pure
            (let@ pat = check_and_bind_pattern (bt_of_pexpr pe) pat in
             let@ e = infer_expr label_context e in
             return (bt_of_expr e, Elet (pat, pe, e)))
        | Esseq (pat, e1, e2) | Ewseq (pat, e1, e2) ->
          let@ e1 = infer_expr label_context e1 in
          pure
            (let@ pat = check_and_bind_pattern (bt_of_expr e1) pat in
             let@ e2 = infer_expr label_context e2 in
             let e_ =
               match e_ with Esseq _ -> Esseq (pat, e1, e2) | _ -> Ewseq (pat, e1, e2)
             in
             return (bt_of_expr e2, e_))
        | Eunseq es ->
          let@ es = ListM.mapM (infer_expr label_context) es in
          let bts = List.map bt_of_expr es in
          return (Tuple bts, Eunseq es)
        | Erun (l, pes) ->
          (match Sym.Map.find_opt l label_context with
           | None ->
             if !Sym.executable_spec_enabled then
               let@ pes = ListM.mapM infer_pexpr pes in
               return (Unit, Erun (l, pes))
             else (* copying from check.ml *)
               fail
                 { loc;
                   msg =
                     Generic (!^"undefined code label" ^/^ Sym.pp l)
                     [@alert "-deprecated"]
                 }
           | Some (Typ lt, _lkind, _) ->
             let@ pes =
               let wrong_number_computational_args () =
                 let has = List.length pes in
                 let expect = AT.count_computational lt in
                 fail
                   { loc; msg = Number_arguments { type_ = `Computational; has; expect } }
               in
               let wrong_number_ghost_args () =
                 let has = 0 in
                 let expect = AT.count_ghost lt in
                 fail { loc; msg = Number_arguments { type_ = `Ghost; has; expect } }
               in
               let rec check_args acc_pes lt pes =
                 Pp.debug 1 (lazy (Pp.item __FUNCTION__ (AT.pp (fun _ -> Pp.empty) lt)));
                 match (lt, pes) with
                 | AT.Computational ((_s, bt), _info, lt'), pe :: pes' ->
                   let@ pe = check_pexpr bt pe in
                   check_args (acc_pes @ [ pe ]) lt' pes'
                 | AT.L _lat, [] -> return acc_pes
                 | AT.Computational _, [] | AT.L _, _ :: _ ->
                   wrong_number_computational_args ()
                 | AT.Ghost _, _ -> wrong_number_ghost_args ()
               in
               (* TODO: fix duplication wrt Check.check_expr, cf.
                     https://github.com/rems-project/cn/issues/210 *)
               check_args [] lt pes
             in
             return (Unit, Erun (l, pes))
           | Some (Inline (args, _body), _lkind, _lloc) ->
             let has = List.length pes in
             let expect = List.length args in
             if has != expect then
               fail
                 { loc; msg = Number_arguments { type_ = `Computational; has; expect } }
             else
               let@ pes =
                 ListM.mapM
                   (fun ((_s, bt), pe) -> check_pexpr bt pe)
                   (List.combine args pes)
               in
               return (Unit, Erun (l, pes)))
        | CN_progs (surfaceprog, cnprogs) ->
          let@ cnprogs = ListM.mapM (check_cnprog check_cn_statement) cnprogs in
          return (Unit, CN_progs (surfaceprog, cnprogs))
        | End _ -> todo ()
      in
      return (Expr (loc, annots, bty, e_))


  and check_expr (label_context : 'body Mu.label_context) (expect : BT.t) expr =
    (* the special-case is needed for pure undef, whose type can't be inferred *)
    let (Expr (loc, annots, _, e_)) = expr in
    let@ () =
      match integer_annot annots with
      | Some ity -> ensure_base_type loc ~expect (Memory.bt_of_sct (Integer ity))
      | _ -> return ()
    in
    match e_ with
    | Epure pe ->
      let@ pe = check_pexpr expect pe in
      return (Mu.Expr (loc, annots, Mu.bt_of_pexpr pe, Epure pe))
    | _ ->
      let@ expr = infer_expr label_context expr in
      (match Mu.bt_of_expr expr with
       | Integer when !cnBV ->
         Pp.debug
           1
           (lazy (Pp.item "warning: inferred integer bt" (Pp_mucore_ast.pp_expr expr)))
       | _ -> ());
      let@ () = ensure_base_type (Mu.loc_of_expr expr) ~expect (Mu.bt_of_expr expr) in
      return expr
end

module WLabel = struct
  let typ l = WArgs.typ (fun _body -> False.False) l
end

module WProc = struct
  module AT = ArgumentTypes
  module LAT = LogicalArgumentTypes
  module Mu = Mucore
  open Mucore

  let label_context
    : ReturnTypes.t -> (Sym.t, 'TY label_def) Pmap.map -> 'TY Mucore.expr label_context m
    =
    fun rt label_defs ->
    PmapM.foldM
      (fun sym def acc ->
         let@ entry =
           match def with
           | Return loc ->
             return (Typ (AT.of_rt rt (LAT.I False.False)), CF.Annot.LAreturn, loc)
           | Loop (loc, label_args_and_body, annots, _loop_info) ->
             let lt = WLabel.typ label_args_and_body in
             let@ lt = WAT.welltyped WFalse.welltyped WFalse.pp "loop" loc lt in
             let kind = Option.get (CF.Annot.get_label_annot annots) in
             return (Typ lt, kind, loc)
           | To_inline (loc, _name, kind, args, body) ->
             let@ args =
               ListM.mapM
                 (fun (s, bt) ->
                    let@ bt = WBT.is_bt loc bt in
                    return (s, bt))
                 args
             in
             (* intentionally not checking body here *)
             return (Inline (args, body), kind, loc)
         in
         return (Sym.Map.add sym entry acc))
      label_defs
      Sym.Map.empty


  let typ p = WArgs.typ (fun (_body, _labels, rt) -> rt) p

  let welltyped : Loc.t -> _ Mu.args_and_body -> _ Mu.args_and_body m =
    fun (loc : Loc.t) (at : 'TY1 Mu.args_and_body) ->
    WArgs.welltyped
      (fun (body, labels, rt) ->
         let@ rt = pure (WRT.welltyped rt) in
         let@ label_context = label_context rt labels in
         let@ labels =
           PmapM.mapM
             (fun _sym def ->
                match def with
                | To_inline (loc, name, annot, args, lbody) ->
                  let@ args =
                    ListM.mapM
                      (fun (s, bt) ->
                         let@ bt = WBT.is_bt loc bt in
                         return (s, bt))
                      args
                  in
                  let@ lbody =
                    pure
                      (let@ () =
                         ListM.iterM
                           (fun (s, bt) -> add_a s bt (loc, lazy (Sym.pp s)))
                           args
                       in
                       BaseTyping.check_expr label_context Unit lbody)
                  in
                  return (To_inline (loc, name, annot, args, lbody))
                | Return loc -> return (Return loc)
                | Loop (loc, label_args_and_body, annots, loop_info) ->
                  let@ label_args_and_body =
                    pure
                      (WArgs.welltyped
                         (fun label_body ->
                            BaseTyping.check_expr label_context Unit label_body)
                         "label"
                         loc
                         label_args_and_body)
                  in
                  return (Loop (loc, label_args_and_body, annots, loop_info)))
             labels
             Sym.compare
         in
         let@ body = pure (BaseTyping.check_expr label_context Unit body) in
         return (body, labels, rt))
      "function"
      loc
      at
end

module WRPD = struct
  module Def = Definition

  let welltyped Def.Predicate.{ loc; pointer; iargs; oarg; clauses; recursive; attrs } =
    (* no need to alpha-rename, because context.ml ensures there's no name clashes *)
    pure
      (let@ () = add_l pointer BT.(Loc ()) (loc, lazy (Pp.string "ptr-var")) in
       let@ iargs =
         ListM.mapM
           (fun (s, bt) ->
              let@ bt = WBT.is_bt loc bt in
              let@ () = add_l s bt (loc, lazy (Pp.string "input-var")) in
              return (s, bt))
           iargs
       in
       let@ oarg_bt = WBT.is_bt loc (snd oarg) in
       let oarg_loc = fst oarg in
       let@ clauses =
         match clauses with
         | None -> return None
         | Some clauses ->
           let@ clauses =
             ListM.fold_leftM
               (fun acc Def.Clause.{ loc; guard; packing_ft } ->
                  let@ guard = WT.check loc BT.Bool guard in
                  pure
                    (let@ packing_ft =
                       WLAT.welltyped
                         (fun it -> WT.check oarg_loc oarg_bt it)
                         T.pp
                         "clause"
                         loc
                         packing_ft
                     in
                     return (acc @ [ Def.Clause.{ loc; guard; packing_ft } ])))
               []
               clauses
           in
           return (Some clauses)
       in
       let oarg = (oarg_loc, oarg_bt) in
       return Def.Predicate.{ loc; pointer; iargs; oarg; clauses; recursive; attrs })


  module G = Graph.Persistent.Digraph.Concrete (Sym)
  module Components = Graph.Components.Make (G)

  let resource_predicate_order predicates =
    let graph = G.empty in
    let graph = Sym.Map.fold (fun p _ graph -> G.add_vertex graph p) predicates graph in
    let graph =
      Sym.Map.fold
        (fun p pdef graph ->
           match pdef.Definition.Predicate.clauses with
           | None -> graph
           | Some clauses ->
             List.fold_left
               (fun graph clause ->
                  let rec aux graph packing_ft =
                    let open LogicalArgumentTypes in
                    match packing_ft with
                    | Define (_, _, packing_ft) -> aux graph packing_ft
                    | Resource ((_, (req, _)), _, packing_ft) ->
                      let graph =
                        match req with
                        | P { name = Owned _; _ } | Q { name = Owned _; _ } -> graph
                        | P { name = PName p'; _ } | Q { name = PName p'; _ } ->
                          G.add_edge graph p p'
                      in
                      aux graph packing_ft
                    | Constraint (_, _, packing_ft) -> aux graph packing_ft
                    | I _return_value -> graph
                  in
                  aux graph clause.Definition.Clause.packing_ft)
               graph
               clauses)
        predicates
        graph
    in
    let sccs = Components.scc_list graph in
    sccs
end

module WLFD = struct
  open Definition.Function

  let welltyped ({ loc; args; return_bt; emit_coq; body } : Definition.Function.t) =
    (* no need to alpha-rename, because context.ml ensures there's no name clashes *)
    pure
      (let@ args =
         ListM.mapM
           (fun (s, bt) ->
              let@ bt = WBT.is_bt loc bt in
              let@ () = add_l s bt (loc, lazy (Pp.string "arg-var")) in
              return (s, bt))
           args
       in
       let@ return_bt = WBT.is_bt loc return_bt in
       let@ body =
         match body with
         | Def body ->
           let@ body = WT.check loc return_bt body in
           return (Def body)
         | Rec_Def body ->
           let@ body = WT.check loc return_bt body in
           return (Rec_Def body)
         | Uninterp -> return Uninterp
       in
       return { loc; args; return_bt; emit_coq; body })


  module G = Graph.Persistent.Digraph.Concrete (Sym)
  module Components = Graph.Components.Make (G)

  let logical_function_order functions =
    let graph = G.empty in
    let graph =
      Sym.Map.fold (fun fname _ graph -> G.add_vertex graph fname) functions graph
    in
    let graph =
      Sym.Map.fold
        (fun fname fdef graph ->
           let calls =
             match fdef.body with
             | Def body -> Terms.preds_of body
             | Rec_Def body -> Terms.preds_of body
             | Uninterp -> Sym.Set.empty
           in
           Sym.Set.fold (fun fname' graph -> G.add_edge graph fname fname') calls graph)
        functions
        graph
    in
    let sccs = Components.scc_list graph in
    sccs
end

module WLemma = struct
  module AT = ArgumentTypes

  let welltyped loc _lemma_s lemma_typ =
    let@ lt =
      WAT.welltyped
        (fun lrt -> pure (WLRT.welltyped lrt))
        LogicalReturnTypes.pp
        "lemma"
        loc
        lemma_typ
    in
    if AT.count_computational lt != 0 then
      fail { loc; msg = Unexpected_computational_args_in_lemma }
    else
      return lt
end

module WDT = struct
  open Mucore

  let welltyped (dt_name, { loc; cases }) =
    let@ _ =
      (* all argument members disjoint *)
      ListM.fold_leftM
        (fun already (id, _) ->
           if IdSet.mem id already then
             (* this should have been checked earlier in compile.ml *)
             assert false
           else
             return (IdSet.add id already))
        IdSet.empty
        (List.concat_map snd cases)
    in
    let@ cases =
      ListM.mapM
        (fun (c, args) ->
           let@ args =
             ListM.mapM
               (fun (id, bt) ->
                  let@ bt = WBT.is_bt loc bt in
                  return (id, bt))
               (List.sort compare_by_fst_id args)
           in
           return (c, args))
        cases
    in
    return (dt_name, { loc; cases })


  module G = Graph.Persistent.Digraph.Concrete (Sym)
  module Components = Graph.Components.Make (G)

  (* Z3 (possibly other solvers, too) does not permit types where in the definition of a
     type t, t is used inside an array, e.g. an integer-t-array. We forbid this here. *)

  let bts_in_dt_constructor_argument (_name, bt) = bt :: BT.contained bt

  let bts_in_dt_case (_constr, args) = List.concat_map bts_in_dt_constructor_argument args

  let bts_in_dt_definition { loc = _; cases } = List.concat_map bts_in_dt_case cases

  let dts_in_dt_definition dt_def =
    List.filter_map BT.is_datatype_bt (bts_in_dt_definition dt_def)


  let check_recursion_ok datatypes =
    let graph = G.empty in
    let graph =
      List.fold_left (fun graph (dt, _) -> G.add_vertex graph dt) graph datatypes
    in
    let graph =
      List.fold_left
        (fun graph (dt, dt_def) ->
           List.fold_left
             (fun graph dt' -> G.add_edge graph dt dt')
             graph
             (dts_in_dt_definition dt_def))
        graph
        datatypes
    in
    let sccs = Components.scc_list graph in
    let@ () =
      ListM.iterM
        (fun scc ->
           let scc_set = Sym.Set.of_list scc in
           ListM.iterM
             (fun dt ->
                let { loc; cases } = List.assoc Sym.equal dt datatypes in
                ListM.iterM
                  (fun (_ctor, args) ->
                     ListM.iterM
                       (fun (id, bt) ->
                          let indirect_deps =
                            Sym.Set.of_list
                              (List.filter_map BT.is_datatype_bt (BT.contained bt))
                          in
                          let bad = Sym.Set.inter indirect_deps scc_set in
                          match Sym.Set.elements bad with
                          | [] -> return ()
                          | dt' :: _ ->
                            let err =
                              !^"Illegal datatype definition."
                              ^/^ !^"Constructor argument"
                              ^^^ squotes (Id.pp id)
                              ^^^ !^"is given type"
                              ^^^ squotes (BT.pp bt)
                              ^^ comma
                              ^^^ !^"which indirectly refers to"
                              ^^^ squotes (BT.pp (Datatype dt'))
                              ^^ dot
                              ^/^ !^"Indirect recursion via map, set, record,"
                              ^^^ !^"or tuple types is not permitted."
                            in
                            fail { loc; msg = Generic err [@alert "-deprecated"] })
                       args)
                  cases)
             scc)
        sccs
    in
    return sccs
end

let datatype = WDT.welltyped

let datatype_recursion = WDT.check_recursion_ok

let logical_function_order = WLFD.logical_function_order

let resource_predicate_order = WRPD.resource_predicate_order

let lemma = WLemma.welltyped

let function_ = WLFD.welltyped

let predicate = WRPD.welltyped

let label_context = WProc.label_context

let to_argument_type = WProc.typ

let procedure = WProc.welltyped

let integer_annot = BaseTyping.integer_annot

let infer_expr = BaseTyping.infer_expr

let check_expr = BaseTyping.check_expr

let check_cn_statement = BaseTyping.check_cn_statement

let function_type = WFT.welltyped

let logical_constraint = WLC.welltyped

let oarg_bt_of_pred = WRS.oarg_bt_of_pred

let request = WReq.welltyped

let default_quantifier_bt = default_quantifier_bt

let infer_term = WT.infer

let check_term = WT.check

let check_ct = WCT.is_ct

let ensure_same_argument_number = ensure_same_argument_number

let ensure_bits_type = ensure_bits_type

let ensure_z_fits_bits_type = ensure_z_fits_bits_type

module type ErrorReader = sig
  type 'a t

  val return : 'a -> 'a t

  val bind : 'a t -> ('a -> 'b t) -> 'b t

  val get_context : unit -> Context.t t

  val lift : ('a, error) Result.t -> 'a t
end

module Lift (M : ErrorReader) : WellTyped_intf.S with type 'a t := 'a M.t = struct
  let lift1 f x =
    let ( let@ ) = M.bind in
    let@ context = M.get_context () in
    M.lift (Result.map fst (run context (f x)))


  let lift2 f x y =
    let ( let@ ) = M.bind in
    let@ context = M.get_context () in
    M.lift (Result.map fst (f x y context))


  let lift3 f x y z =
    let ( let@ ) = M.bind in
    let@ context = M.get_context () in
    M.lift (Result.map fst (f x y z context))


  let datatype x = lift1 datatype x

  let datatype_recursion = lift1 datatype_recursion

  let logical_function_order = logical_function_order

  let resource_predicate_order = resource_predicate_order

  let lemma x y z = lift3 lemma x y z

  let function_ = lift1 function_

  let predicate = lift1 predicate

  let label_context rt m = lift2 label_context rt m

  let to_argument_type = to_argument_type

  let procedure x y = lift2 procedure x y

  let integer_annot = integer_annot

  let infer_expr x y = lift2 infer_expr x y

  let check_expr x y z = lift3 check_expr x y z

  let check_cn_statement ?(warn = false) y z =
    let ( let@ ) = M.bind in
    let@ context = M.get_context () in
    M.lift (Result.map fst (check_cn_statement ~warn y z context))


  let function_type = lift3 function_type

  let logical_constraint = lift2 logical_constraint

  let request = lift2 request

  let oarg_bt_of_pred = lift2 oarg_bt_of_pred

  let default_quantifier_bt = default_quantifier_bt

  let infer_term x = lift1 infer_term x

  let check_term x y z = lift3 check_term x y z

  let check_ct = lift2 check_ct

  let err_if_ct_void = lift3 err_if_ct_void

  let ensure_same_argument_number loc type_ n ~expect =
    let ( let@ ) = M.bind in
    let@ context = M.get_context () in
    M.lift
      (Result.map fst (run context (ensure_same_argument_number loc type_ n ~expect)))


  (** TODO This should be removed, but there is a discrepancy between WellTyped
      and Check for base typing for bounded_binops. *)
  let ensure_base_type loc ~expect has =
    (* if not (BT.equal expect has) then                                                     *)
    (*   failwith ("has: " ^ Pp.plain (BT.pp has) ^ ", expect: " ^ Pp.plain (BT.pp expect)); *)
    (* M.return ()                                                                           *)
    let ( let@ ) = M.bind in
    let@ context = M.get_context () in
    M.lift (Result.map fst (run context (ensure_base_type loc has ~expect)))


  (** TODO If this crashes, figure out why WellTyped did not catch it earlier.
      If it doesn't, then just delete it *)
  let ensure_bits_type =
    (* assert (match bt with BT.Bits _ -> true | _ -> false); *)
    (* M.return ()                                            *)
    lift2 ensure_bits_type


  let ensure_z_fits_bits_type = lift3 ensure_z_fits_bits_type
end
