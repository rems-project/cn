module MT = MakeTerm
module BT = BaseTypes
module LRT = LogicalReturnTypes
module RT = ReturnTypes
module AT = ArgumentTypes
module LAT = LogicalArgumentTypes
module TE = TypeErrors
module Loc = Locations
module LF = Definition.Function
module LC = LogicalConstraints
module IdSet = Set.Make (Id)
module StringSet = Set.Make (String)
module StringMap = Map.Make (String)
module CI = Coq_ir

let rec pat_to_itp_ir pat =
  match pat with
  | Terms.Pat (Terms.PSym sym, _, _) -> CI.ITP_pSym (CI.ITP_sym sym)
  | Terms.Pat (Terms.PWild, _, _) -> CI.ITP_pWild
  | Terms.Pat (Terms.PConstructor (c_nm, id_ps), _, _) ->
    CI.ITP_pConstructor (CI.ITP_sym c_nm, List.map (fun x -> pat_to_itp_ir (snd x)) id_ps)


let struct_layout_field_bts xs =
  let open Memory in
  let xs2 =
    List.filter (fun x -> Option.is_some x.member_or_padding) xs
    |> List.sort (fun (x : struct_piece) y -> Int.compare x.offset y.offset)
    |> List.filter_map (fun x -> x.member_or_padding)
  in
  (List.map fst xs2, List.map (fun x -> Memory.bt_of_sct (snd x)) xs2)


let get_struct_xs struct_decls tag =
  let def, _fam = Sym.Map.find tag struct_decls in
  struct_layout_field_bts def


(* CN basetypes to ITP_IR *)
let rec bt_to_itp_ir (gl : Global.t) (bt : BT.t) =
  match bt with
  | BaseTypes.Bool -> CI.ITP_Bool
  | BaseTypes.Integer -> CI.ITP_Integer
  | BaseTypes.Bits (sign, i) ->
    (match sign with
     | BT.Signed -> CI.ITP_Bits (CI.ITP_Signed, i)
     | BT.Unsigned -> CI.ITP_Bits (CI.ITP_Unsigned, i))
  | BaseTypes.Map (x, y) ->
    let enc_x = bt_to_itp_ir gl x in
    let enc_y = bt_to_itp_ir gl y in
    CI.ITP_Map (enc_x, enc_y)
  | BaseTypes.Struct tag ->
    let _, fld_bts = get_struct_xs gl.struct_decls tag in
    let enc_fld_bts = List.map (bt_to_itp_ir gl) fld_bts in
    CI.ITP_Struct (CI.ITP_sym tag, enc_fld_bts)
  | BaseTypes.Record mems ->
    let enc_mem_bts = List.map (bt_to_itp_ir gl) (List.map snd mems) in
    CI.ITP_Record enc_mem_bts
  | BaseTypes.Loc () -> CI.ITP_Loc
  (* todo: probably not right *)
  | BaseTypes.Datatype tag -> CI.ITP_Datatype (CI.ITP_sym tag)
  | BaseTypes.List _bt2 -> CI.ITP_List (bt_to_itp_ir gl bt)
  | BaseTypes.Unit -> CI.ITP_Unit
  | BaseTypes.MemByte -> CI.ITP_Membyte
  | BaseTypes.Real -> CI.ITP_Real
  | BaseTypes.Alloc_id -> CI.ITP_Alloc_id
  | BaseTypes.CType -> CI.ITP_CType
  | BaseTypes.Tuple bts -> CI.ITP_Tuple (List.map (bt_to_itp_ir gl) bts)
  | BaseTypes.Set _ -> CI.ITP_Set (bt_to_itp_ir gl bt)
  | BaseTypes.Option _ -> failwith "unsupported" (* TODO(HK): added just for plumbing *)


(* map each mutually recursive list of datatypes to mutually recursive lists of itp_ir *)
let dt_to_itp_ir (gl : Global.t) nm =
  (* find the info of a datatype *)
  let dt_info = Sym.Map.find nm gl.datatypes in
  (* get its params and translate them*)
  let dt_args = List.map (fun (_, bt) -> bt_to_itp_ir gl bt) dt_info.all_params in
  (* find the info of a constructor, given its name*)
  let constr_info constr = Sym.Map.find constr gl.datatype_constrs in
  (* get the argument types of the constructor *)
  let constr_argTs constrs_nms =
    List.map (fun (_, bt) -> bt_to_itp_ir gl bt) constrs_nms
  in
  let constrs =
    List.map
      (fun c -> CI.ITP_constr (CI.ITP_sym c, constr_argTs (constr_info c).params))
      dt_info.constrs
  in
  CI.ITP_dt (CI.ITP_sym nm, dt_args, constrs)


let dtypes_to_itp_ir (gl : Global.t) (dtyps : Sym.t list list) =
  (* translate one particular clump of mutually recursive definitoins *)
  let dtype_clump_to_itp_ir (gl : Global.t) (nms : Sym.t list) =
    List.map (dt_to_itp_ir gl) nms
  in
  (* wrap them all together into a big list of lists *)
  List.map (dtype_clump_to_itp_ir gl) dtyps


let find_tuple_element (eq : 'a -> 'a -> bool) (x : 'a) (ys : 'a list) =
  let n_ys = List.mapi (fun i y -> (i, y)) ys in
  match List.find_opt (fun (_i, y) -> eq x y) n_ys with
  | None -> (0, 0)
  | Some (i, _) -> (i, List.length ys)


(* translate index terms to itp_ir *)
let it_to_itp_ir global it b =
  let rec f comp_bool it =
    let aux t = f comp_bool t in
    let enc_prop = Option.is_none comp_bool in
    let with_is_true =
      enc_prop && BaseTypes.equal (Terms.Normal.get_bt it) BaseTypes.Bool
    in
    let bt = bt_to_itp_ir global (Terms.Normal.get_bt it) in
    match Terms.Normal.get_term it with
    | Terms.Sym s -> CI.ITP_sym_term (CI.ITP_sym s)
    | Terms.Const l ->
      (match l with
       | Terms.Bool b ->
         if with_is_true then
           CI.ITP_const (CI.ITP_bool_prop b)
         else
           CI.ITP_const (CI.ITP_bool b)
       | Terms.Z z -> CI.ITP_const (CI.ITP_Z z)
       | Terms.Bits (info, z) -> CI.ITP_const (CI.ITP_bits (BT.normalise_to_range info z))
       | Terms.Q _ -> CI.ITP_unsupported_pure "Unsupported const Q"
       | Terms.MemByte _ -> CI.ITP_unsupported_pure "Unsupported const membyte"
       | Terms.Pointer _ -> CI.ITP_unsupported_pure "Unsupported const pointer"
       | Terms.Alloc_id _ -> CI.ITP_unsupported_pure "Unsupported const alloc_id"
       | Terms.Unit -> CI.ITP_const CI.ITP_unit
       | Terms.Null -> CI.ITP_const (CI.ITP_Z Z.zero)
       | Terms.CType_const _ -> CI.ITP_unsupported_pure "Unsupported const ctype"
       | Terms.Default _ -> CI.ITP_unsupported_pure "Unsupported const default")
    | Terms.Unop (op, a) ->
      let x = aux a in
      (match op with
       | Terms.Not ->
         if enc_prop then
           CI.ITP_unop (CI.ITP_neg_prop, x, bt)
         else
           CI.ITP_unop (CI.ITP_neg, x, bt)
       | Terms.BW_FFS -> CI.ITP_unop (CI.ITP_BW_FFS, x, bt)
       | Terms.BW_CTZ -> CI.ITP_unop (CI.ITP_BW_CTZ, x, bt)
       | _ -> CI.ITP_unsupported_pure "Unsupported unop")
    | Terms.Binop (op, a, b) ->
      let x = aux a in
      let y = aux b in
      (match op with
       | Add -> CI.ITP_binop (CI.ITP_add, x, y, bt)
       | Sub -> CI.ITP_binop (CI.ITP_sub, x, y, bt)
       | Mul -> CI.ITP_binop (CI.ITP_mul, x, y, bt)
       | Div -> CI.ITP_binop (CI.ITP_div, x, y, bt)
       | Mod -> CI.ITP_binop (CI.ITP_mod, x, y, bt)
       (* TODO: this can't be right: mod and rem aren't the same
      - maybe they have the same semantics as Coq Z.modulo/Z.rem *)
       | Rem -> CI.ITP_binop (CI.ITP_rem, x, y, bt)
       | LT ->
         if enc_prop then
           CI.ITP_binop (CI.ITP_lt_prop, x, y, bt)
         else
           CI.ITP_binop (CI.ITP_lt, x, y, bt)
       | LE ->
         if enc_prop then
           CI.ITP_binop (CI.ITP_le_prop, x, y, bt)
         else
           CI.ITP_binop (CI.ITP_le, x, y, bt)
       | Exp -> CI.ITP_binop (CI.ITP_exp, x, y, bt)
       | BW_Xor -> CI.ITP_binop (CI.ITP_bwxor, x, y, bt)
       | BW_And -> CI.ITP_binop (CI.ITP_bwand, x, y, bt)
       | BW_Or -> CI.ITP_binop (CI.ITP_bwor, x, y, bt)
       | EQ ->
         let comp = Some (it, "argument of equality") in
         let operand_bt = bt_to_itp_ir global (Terms.get_bt a) in
         if enc_prop then
           CI.ITP_binop (CI.ITP_eq_prop, f comp a, f comp b, operand_bt)
         else
           CI.ITP_binop (CI.ITP_eq, f comp a, f comp b, operand_bt)
       | LEPointer ->
         if enc_prop then
           CI.ITP_binop (CI.ITP_le_prop, x, y, bt)
         else
           CI.ITP_binop (CI.ITP_le, x, y, bt)
       | LTPointer ->
         if enc_prop then
           CI.ITP_binop (CI.ITP_lt_prop, x, y, bt)
         else
           CI.ITP_binop (CI.ITP_lt, x, y, bt)
       | And ->
         if enc_prop then
           CI.ITP_binop (CI.ITP_and_prop, x, y, bt)
         else
           CI.ITP_binop (CI.ITP_and, x, y, bt)
       | Or ->
         if enc_prop then
           CI.ITP_binop (CI.ITP_or_prop, x, y, bt)
         else
           CI.ITP_binop (CI.ITP_or, x, y, bt)
       | Implies ->
         if enc_prop then
           CI.ITP_binop (CI.ITP_impl_prop, x, y, bt)
         else
           CI.ITP_binop (CI.ITP_impl, x, y, bt)
       | Min -> CI.ITP_ite (CI.ITP_binop (CI.ITP_lt, x, y, bt), x, y)
       | Max -> CI.ITP_ite (CI.ITP_binop (CI.ITP_lt, x, y, bt), y, x)
       | ShiftLeft when BT.equal (Terms.get_bt it) BT.Integer ->
         let two = CI.ITP_const (CI.ITP_Z (Z.of_int 2)) in
         CI.ITP_binop (CI.ITP_mul, x, CI.ITP_binop (CI.ITP_exp, two, y, bt), bt)
       | ShiftRight when BT.equal (Terms.get_bt it) BT.Integer ->
         let two = CI.ITP_const (CI.ITP_Z (Z.of_int 2)) in
         CI.ITP_binop (CI.ITP_div, x, CI.ITP_binop (CI.ITP_exp, two, y, bt), bt)
       | ShiftLeft | ShiftRight | SetUnion | SetIntersection | SetDifference | SetMember
       | Subset | BW_CLZ_Z | BW_CTZ_Z | BW_FFS_Z | BW_FLS_Z ->
         CI.ITP_unsupported_pure "Unsupported binop")
    | Terms.Match (x, cases) ->
      let comp = Some (it, "case-discriminant") in
      let br (pat, rhs) = (pat_to_itp_ir pat, aux rhs) in
      CI.ITP_match (f comp x, List.map br cases)
    | Terms.ITE (sw, x, y) ->
      let comp = Some (it, "if-condition") in
      CI.ITP_ite (f comp sw, aux x, aux y)
    | Terms.EachI ((i1, (s, t), i2), x) ->
      CI.ITP_eachI ((i1, (CI.ITP_sym s, bt_to_itp_ir global t), i2), aux x)
    | Terms.MapSet (m, x, y) -> CI.ITP_mapset (aux m, aux x, aux y)
    | Terms.MapGet (m, x) -> CI.ITP_mapget (aux m, aux x)
    | Terms.RecordMember (t, m) ->
      let flds = BT.record_bt (Terms.Normal.get_bt t) in
      let ix = find_tuple_element Id.equal m (List.map fst flds) in
      CI.ITP_recordmember (aux t, CI.ITP_id m, ix)
    | Terms.RecordUpdate ((t, m), x) ->
      let flds = BT.record_bt (Terms.Normal.get_bt t) in
      let ix = find_tuple_element Id.equal m (List.map fst flds) in
      CI.ITP_recordupdate ((aux t, CI.ITP_id m), aux x, ix)
    | Terms.Record mems -> CI.ITP_record (List.map aux (List.map snd mems))
    | Terms.StructMember (t, m) ->
      let tag = BaseTypes.struct_bt (Terms.Normal.get_bt t) in
      let mems, _bts = get_struct_xs global.struct_decls tag in
      let ix = find_tuple_element Id.equal m mems in
      CI.ITP_structmember (aux t, CI.ITP_id m, ix)
    | Terms.StructUpdate ((t, m), x) ->
      let tag = BaseTypes.struct_bt (Terms.Normal.get_bt t) in
      let mems, _bts = get_struct_xs global.struct_decls tag in
      let ix = find_tuple_element Id.equal m mems in
      CI.ITP_structupdate ((aux t, CI.ITP_id m), aux x, ix)
    | Terms.Cast (cbt, t) -> CI.ITP_cast (bt_to_itp_ir global cbt, aux t)
    | Terms.Apply (name, args) -> CI.ITP_apply (CI.ITP_sym name, List.map aux args)
    (* | Terms.Good (_, t) -> CI.ITP_good (aux t) *)
    | Terms.Good (_, _) -> CI.ITP_good
    | Terms.Representable (ct, t2) when Option.is_some (Sctypes.is_struct_ctype ct) ->
      (match Sctypes.is_struct_ctype ct with
       | Some s ->
         CI.ITP_representable (CI.ITP_sym s, CI.ITP_Struct (CI.ITP_sym s, []), aux t2)
       | None ->
         CI.ITP_unsupported_pure
           "Unsupported representable (why are we in the None case?)")
    | Terms.Constructor (nm, id_args) ->
      let comp = Some (it, "datatype contents") in
      (* assuming here that the id's are in canonical order *)
      CI.ITP_constructor (CI.ITP_sym nm, List.map (fun x -> f comp (snd x)) id_args)
    | Terms.WrapI (ity, arg) ->
      let maxInt = Memory.max_integer_type ity in
      let minInt = Memory.min_integer_type ity in
      CI.ITP_wrapI (minInt, maxInt, aux arg)
    | Terms.Let ((nm, x), y) -> CI.ITP_let_pure (CI.ITP_sym nm, aux x, aux y)
    | Terms.ArrayShift { base; ct; index } ->
      let size_of_ct = Z.of_int @@ Memory.size_of_ctype ct in
      (* do a + b * c*)
      CI.ITP_arrayshift (aux base, size_of_ct, aux index)
    | Terms.OffsetOf (tag, member) ->
      let decl = Sym.Map.find tag global.struct_decls in
      let v = Option.get (Memory.struct_member_offset decl member) in
      f comp_bool (MT.int_lit_ v (Terms.get_bt it) (Terms.get_loc it))
    | Terms.SizeOf ct ->
      f
        comp_bool
        (MT.int_lit_ (Memory.size_of_ctype ct) (Terms.get_bt it) (Terms.get_loc it))
    | Terms.Tuple _ -> CI.ITP_unsupported_pure "Unsupported tuple"
    | Terms.NthTuple (_, _) -> CI.ITP_unsupported_pure "Unsupported nth tuple"
    | Terms.Struct (_, _) -> CI.ITP_unsupported_pure "Unsupported struct"
    | Terms.MemberShift _ -> CI.ITP_unsupported_pure "Unsupported member shift"
    | Terms.AddrAllocId _ -> CI.ITP_unsupported_pure "Unsupported addr-alloc-id"
    | Terms.HasAllocId _ -> CI.ITP_unsupported_pure "Unsupported has alloc id"
    | Terms.Nil _ -> CI.ITP_unsupported_pure "Unsupported nil"
    | Terms.Cons (_, _) -> CI.ITP_unsupported_pure "Unsupported cons"
    | Terms.Head _ -> CI.ITP_unsupported_pure "Unsupported head"
    | Terms.Tail _ -> CI.ITP_unsupported_pure "Unsupported tail"
    | Terms.Representable (_, _) -> CI.ITP_unsupported_pure "Unsupported representable"
    | Terms.Aligned a ->
      f
        comp_bool
        (MT.divisible_ (MT.addr_ a.t (Terms.get_loc it), a.align) (Terms.get_loc it))
    | Terms.MapConst (_, _) -> CI.ITP_unsupported_pure "Unsupported map const"
    | Terms.MapDef (_, _) -> CI.ITP_unsupported_pure "Unsupported map def"
    | Terms.CN_None _ | Terms.CN_Some _ | Terms.IsSome _ | Terms.GetOpt _ ->
      CI.ITP_unsupported_pure "Unsupported map def" (* TODO(HK): added for plumbing *)
    | Terms.FromBytes _ -> CI.ITP_unsupported_pure "Unsupported from_bytes"
    | Terms.FromBytesInit _ -> CI.ITP_unsupported_pure "Unsupported from_bytes_init"
    | Terms.FromBytesGood _ -> CI.ITP_unsupported_pure "Unsupported from_bytes_good"
  in
  f b it


(* unpacking LogicalConstraints *)
let lc_to_itp_ir (gl : Global.t) (t : LC.t) =
  match t with
  | LC.T t ->
    (match it_to_itp_ir gl t None with
     | CI.ITP_good -> CI.ITP_Good
     | _ -> CI.ITP_Pure (it_to_itp_ir gl t None))
  | LC.Forall ((sym, bt), it) ->
    CI.ITP_Forall
      (CI.ITP_sym sym, bt_to_itp_ir gl bt, CI.ITP_Pure (it_to_itp_ir gl it None))


(* TODO(HK): added this auxiliary function for plumbing *)
let q_step_to_itp_ir (step : Sctypes.t) : CI.itp_pure_term =
  CI.ITP_const (CI.ITP_Z (Z.of_int (Memory.size_of_ctype step)))


(* Unpacking LogicalReturnTypes *)
let rec lrt_to_itp_ir (gl : Global.t) (t : LRT.t) =
  match t with
  | LAT.Constraint (lc, _, t) ->
    let d = lrt_to_itp_ir gl t in
    let c = lc_to_itp_ir gl lc in
    CI.ITP_Star (c, d)
  | LAT.Define ((sym, it), _, t) ->
    let d = lrt_to_itp_ir gl t in
    let l = it_to_itp_ir gl it None in
    CI.ITP_Let_Resource (CI.ITP_sym sym, l, d)
  | LAT.I () -> CI.ITP_Empty_Heap
  | LAT.Resource ((nm, (req, bt)), _, t) ->
    (match req with
     | P p ->
       (match p.name with
        | Owned (_, init) ->
          (match init with
           | Init ->
             let op_nm =
               match bt with
               | BaseTypes.Bits _ -> "Owned_int"
               | BaseTypes.Struct nm -> "Owned_" ^ Sym.pp_string nm
               | _ -> "Unsupported owned_LRT type"
             in
             CI.ITP_Exists
               ( CI.ITP_sym nm,
                 bt_to_itp_ir gl bt,
                 ITP_Owned
                   ( op_nm,
                     it_to_itp_ir gl p.pointer None,
                     CI.ITP_sym nm,
                     lrt_to_itp_ir gl t ) )
           | Uninit ->
             ITP_Block
               ( CI.ITP_sym nm,
                 bt_to_itp_ir gl bt,
                 lrt_to_itp_ir gl t,
                 it_to_itp_ir gl p.pointer None ))
        | PName p_nm ->
          CI.ITP_Exists
            ( CI.ITP_sym nm,
              bt_to_itp_ir gl bt,
              CI.ITP_Star
                ( ITP_PName
                    ( CI.ITP_sym nm,
                      CI.ITP_sym p_nm,
                      List.map (fun x -> it_to_itp_ir gl x None) p.iargs,
                      it_to_itp_ir gl p.pointer None ),
                  lrt_to_itp_ir gl t ) ))
     | Q q ->
       (match q.name with
        | Owned _ ->
          CI.ITP_Exists
            ( CI.ITP_sym nm,
              ITP_List ITP_Integer,
              CI.ITP_Each
                ( CI.ITP_sym nm,
                  it_to_itp_ir gl q.pointer None,
                  (* permission *)
                  it_to_itp_ir gl q.permission None,
                  (* term *)
                  lrt_to_itp_ir gl t ) )
        | PName _ -> CI.ITP_Unsupported_Resource "unsupported Qpred PName in LRT"))


(* Unpacking LogicalArgumentTypes that wrap IndexTerms (i.e. in resource predicates) *)
(* These are clauses, e.g. they are existentials connected with star, rather than foralls with wands *)
let rec it_lat_to_itp_ir (gl : Global.t) (t : Terms.Normal.t LAT.t) =
  match t with
  | LAT.Define ((sym, it), _, t) ->
    let d = it_lat_to_itp_ir gl t in
    let l = it_to_itp_ir gl it None in
    CI.ITP_Define (CI.ITP_sym sym, l, d)
  | LAT.Constraint (lc, _, t) ->
    let c = lc_to_itp_ir gl lc in
    let d = it_lat_to_itp_ir gl t in
    CI.ITP_Star (c, d)
  | LAT.I t ->
    CI.ITP_Pure
      (CI.ITP_binop (CI.ITP_eq_prop, CI.ITP_retsym, it_to_itp_ir gl t None, CI.ITP_Bool))
  | LAT.Resource ((nm, (req, bt)), _, t) ->
    (match req with
     | P p ->
       (match p.name with
        | Owned (_, init) ->
          (match init with
           | Init ->
             let op_nm =
               match bt with
               | BaseTypes.Bits _ -> "Owned_int"
               | BaseTypes.Loc _ -> "Owned_int"
               | BaseTypes.Map _ -> "Owned_int"
               | BaseTypes.Struct nm -> "Owned_" ^ Sym.pp_string nm
               | _ -> "Unsupported owned_LRT type"
             in
             CI.ITP_Exists
               ( CI.ITP_sym nm,
                 bt_to_itp_ir gl bt,
                 ITP_Owned
                   ( op_nm,
                     it_to_itp_ir gl p.pointer None,
                     CI.ITP_sym nm,
                     it_lat_to_itp_ir gl t ) )
             (* TODO: forall case if if_clause is false? *)
           | Uninit ->
             ITP_Block
               ( CI.ITP_sym nm,
                 bt_to_itp_ir gl bt,
                 it_lat_to_itp_ir gl t,
                 it_to_itp_ir gl p.pointer None ))
        | PName p_nm ->
          CI.ITP_Exists
            ( CI.ITP_sym nm,
              bt_to_itp_ir gl bt,
              CI.ITP_Star
                ( ITP_PName
                    ( CI.ITP_sym nm,
                      CI.ITP_sym p_nm,
                      List.map (fun x -> it_to_itp_ir gl x None) p.iargs,
                      it_to_itp_ir gl p.pointer None ),
                  it_lat_to_itp_ir gl t ) ))
     (* Can iterated resources even appear here? *)
     | Q q ->
       (match q.name with
        | Owned _ -> CI.ITP_Unsupported_Resource "unsupported Qpred Owned in LRT"
        | PName _ -> CI.ITP_Unsupported_Resource "unsupported Qpred PName in LRT"))


(* Unpacking LogicalArgumentTypes that wrap LogicalReturnTypes *)
let rec lrtlat_to_itp_ir (gl : Global.t) t =
  match t with
  | LAT.Define ((sym, it), _, t) ->
    let d = lrtlat_to_itp_ir gl t in
    let l = it_to_itp_ir gl it None in
    CI.ITP_Define (CI.ITP_sym sym, l, d)
  | LAT.Constraint (lc, _, t) ->
    let c = lc_to_itp_ir gl lc in
    let d = lrtlat_to_itp_ir gl t in
    CI.ITP_Wand (c, d)
  | LAT.I t -> lrt_to_itp_ir gl t
  | LAT.Resource ((nm, (req, bt)), _, t) ->
    (match req with
     | P p ->
       (match p.name with
        | Owned (_, init) ->
          (match init with
           | Init ->
             let op_nm =
               match bt with
               | BaseTypes.Bits _ -> "Owned_int"
               | BaseTypes.Loc _ -> "Owned_int"
               | BaseTypes.Map _ -> "Owned_int"
               | BaseTypes.Struct nm -> "Owned_" ^ Sym.pp_string nm
               | _ -> "Unsupported owned_LRT type"
             in
             CI.ITP_Forall
               ( CI.ITP_sym nm,
                 bt_to_itp_ir gl bt,
                 ITP_Owned
                   ( op_nm,
                     it_to_itp_ir gl p.pointer None,
                     CI.ITP_sym nm,
                     lrtlat_to_itp_ir gl t ) )
           | Uninit ->
             ITP_Block
               ( CI.ITP_sym nm,
                 bt_to_itp_ir gl bt,
                 lrtlat_to_itp_ir gl t,
                 it_to_itp_ir gl p.pointer None ))
        | PName p_nm ->
          CI.ITP_Forall
            ( CI.ITP_sym nm,
              bt_to_itp_ir gl bt,
              CI.ITP_Wand
                ( ITP_PName
                    ( CI.ITP_sym nm,
                      CI.ITP_sym p_nm,
                      List.map (fun x -> it_to_itp_ir gl x None) p.iargs,
                      it_to_itp_ir gl p.pointer None ),
                  lrtlat_to_itp_ir gl t ) ))
     | Q q ->
       (match q.name with
        | Owned (_, init) ->
          (match init with
           | Init ->
             CI.ITP_Forall
               ( CI.ITP_sym nm,
                 ITP_List ITP_Integer,
                 CI.ITP_Each
                   ( CI.ITP_sym nm,
                     it_to_itp_ir gl q.pointer None,
                     (* permission *)
                     it_to_itp_ir gl q.permission None,
                     (* term *)
                     lrtlat_to_itp_ir gl t ) )
           | Uninit ->
             ITP_Block
               ( CI.ITP_sym nm,
                 bt_to_itp_ir gl bt,
                 lrtlat_to_itp_ir gl t,
                 it_to_itp_ir gl q.pointer None ))
          (* todo: Each stuff*)
        | PName _ -> ITP_Unsupported_Resource "unsupported Qpred PName in LRT"))


(* Main translation function for lemmas *)
let rec lemmat_to_itp_ir (gl : Global.t) (ftyp : AT.lemmat) =
  match ftyp with
  | AT.Computational ((sym, bt), _, t) | AT.Ghost ((sym, bt), _, t) ->
    let d = lemmat_to_itp_ir gl t in
    CI.ITP_Forall (CI.ITP_sym sym, bt_to_itp_ir gl bt, d)
  | AT.L t -> lrtlat_to_itp_ir gl t


(* Translating all functions for the global typing context *)
let fun_to_itp_ir (gl : Global.t) nm =
  let open Definition.Function in
  let def = Sym.Map.find nm gl.logical_functions in
  let arg_tys = List.map (fun (nm, bt) -> (CI.ITP_sym nm, bt_to_itp_ir gl bt)) def.args in
  match def.body with
  | Uninterp ->
    CI.ITP_fun_uninterp
      (CI.ITP_sym nm, CI.ITP_uninterp, arg_tys, bt_to_itp_ir gl def.return_bt)
  | Def body ->
    CI.ITP_fun_def
      ( CI.ITP_sym nm,
        CI.ITP_def (it_to_itp_ir gl body (Some (body, "logical fun def"))),
        arg_tys,
        bt_to_itp_ir gl def.return_bt )
  | Rec_Def body ->
    CI.ITP_fun_def
      ( CI.ITP_sym nm,
        CI.ITP_recdef (it_to_itp_ir gl body (Some (body, "logical fun recdef"))),
        arg_tys,
        bt_to_itp_ir gl def.return_bt )


let logical_funs_to_itp_ir (gl : Global.t) (funs : Sym.t list list) =
  let logicalfun_clump_to_itp_ir (gl : Global.t) (nms : Sym.t list) =
    List.map (fun_to_itp_ir gl) nms
  in
  let is_uninterp a =
    match a with CI.ITP_fun_uninterp _ -> true | CI.ITP_fun_def _ -> false
  in
  let translated_funs = List.map (logicalfun_clump_to_itp_ir gl) funs in
  ( List.filter (fun x -> is_uninterp (List.hd x)) translated_funs,
    List.filter (fun x -> not (is_uninterp (List.hd x))) translated_funs )


(* Translating all resource predicates for the global typing context *)

let pred_to_itp_ir (gl : Global.t) (nm : Sym.t) =
  let open Definition.Predicate in
  let pred = Sym.Map.find nm gl.resource_predicates in
  let translate_one_clause (clause : Definition.Clause.t) =
    CI.ITP_clause
      ([ it_to_itp_ir gl clause.guard None ], it_lat_to_itp_ir gl clause.packing_ft)
  in
  let args = List.map (fun (nm, bt) -> (CI.ITP_sym nm, bt_to_itp_ir gl bt)) pred.iargs in
  (* distinguishing between defined and uninterpreted predicates *)
  match pred.clauses with
  | Some clauses ->
    Either.Left
      ( CI.ITP_sym nm,
        CI.ITP_sym pred.pointer,
        args,
        bt_to_itp_ir gl (snd pred.oarg),
        List.map translate_one_clause clauses )
  | None ->
    Either.Right
      (CI.ITP_sym nm, CI.ITP_sym pred.pointer, args, bt_to_itp_ir gl (snd pred.oarg))


let resource_pred_to_itp_ir (gl : Global.t) (preds : Sym.t list list) =
  let rpred_clump_to_itp_ir (gl : Global.t) (nms : Sym.t list) =
    let translated = List.map (pred_to_itp_ir gl) nms in
    match translated with
    | Either.Left _ :: _ ->
      (* check if all clauses are left as well*)
      let preds =
        List.map
          (function
            | Either.Left (name, ptr, args, ret_bt, clauses) ->
              CI.{ name; ptr; args; ret_bt; clauses }
            | _ -> failwith "Unexpected predicate structure")
          translated
      in
      Stdlib.Either.Left preds
    | [ Either.Right (nm, ptr, args, ret_bt) ] ->
      Stdlib.Either.Right (nm, ptr, args, ret_bt)
    | _ -> failwith "Unexpected predicate structure"
  in
  List.partition_map (rpred_clump_to_itp_ir gl) preds


(* translate the whole global context to itp_ir *)

let cn_to_itp_ir (global : Global.t) (lemmata : (Sym.t * (Loc.t * AT.lemmat)) list) =
  (* 1. Translate the datatypes *)
  let translated_dtypes =
    if Option.is_some global.datatype_order then
      dtypes_to_itp_ir global (Option.get global.datatype_order)
    else
      []
  in
  (* 2. Translate the logical functions *)
  let translated_logical_funs =
    if Option.is_some global.logical_function_order then
      logical_funs_to_itp_ir global (Option.get global.logical_function_order)
    else
      ([], [])
  in
  (* 3. Translate the resource predicates (todo) *)
  let translated_pred_groups, translated_uninterp_preds =
    if Option.is_some global.resource_predicate_order then
      resource_pred_to_itp_ir global (Option.get global.resource_predicate_order)
    else
      ([], [])
  in
  (* 4. Translate the lemma statement *)
  let translate_lemmas ((sym : Sym.t), (_, lemmat)) =
    let d = lemmat_to_itp_ir global lemmat in
    CI.ITP_lemma (CI.ITP_sym sym, d)
  in
  (* gives a list of pairs: (lemma name, translated lemma)*)
  CI.ITP_gl
    ( translated_dtypes,
      translated_logical_funs,
      translated_pred_groups,
      translated_uninterp_preds,
      List.map translate_lemmas lemmata )
