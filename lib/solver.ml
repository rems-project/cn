module SMT = Simple_smt
module T = Terms.Normal
module MT = MakeTerm
open Terms
open MT
module LC = LogicalConstraints
module CTypeMap = Map.Make (Sctypes)
module IntMap = Map.Make (Int)
module IntSet = Set.Make (Int)
open Global
open Pp

let cnBV = BaseTypes.cnBV

let inc_enabled = ref true

let inc_timeout = ref (Some 200)

let hybrid = ref true

let always_interp = MT.always_interp

(** Functions that pick names for things. *)
module CN_Names = struct
  let fn_name x = Sym.pp_string_no_nums x ^ "_" ^ string_of_int (Sym.num x)

  let named_expr_name = "_cn_named"

  let struct_name x = Sym.pp_string_no_nums x ^ "_" ^ string_of_int (Sym.num x)

  let struct_con_name x = Sym.pp_string_no_nums x ^ "_" ^ string_of_int (Sym.num x)

  let struct_field_name x = Id.get_string x ^ "_struct_fld"

  let datatype_name x = Sym.pp_string_no_nums x ^ "_" ^ string_of_int (Sym.num x)

  let datatype_con_name x = Sym.pp_string_no_nums x ^ "_" ^ string_of_int (Sym.num x)

  let datatype_field_name x = Id.get_string x ^ "_data_fld"

  let mul bt = "mul_uf_" ^ Pp.plain (BT.pp bt)

  let div bt = "div_uf_" ^ Pp.plain (BT.pp bt)

  let exp bt = "exp_uf_" ^ Pp.plain (BT.pp bt)

  let rem bt = "rem_uf_" ^ Pp.plain (BT.pp bt)

  let mod' bt = "mod_uf_" ^ Pp.plain (BT.pp bt)

  let bw_and bt = "bw_and_" ^ Pp.plain (BT.pp bt)

  let bw_or bt = "bw_or_" ^ Pp.plain (BT.pp bt)

  let bw_xor bt = "bw_xor_" ^ Pp.plain (BT.pp bt)

  let bw_clz_z bt = "bw_clz_z_" ^ Pp.plain (BT.pp bt)

  let bw_ctz_z bt = "bw_ctz_z_" ^ Pp.plain (BT.pp bt)

  let to_declare = [ mul; div; exp; rem; mod'; bw_and; bw_or; bw_xor; bw_clz_z; bw_ctz_z ]
end

type solver_frame =
  { mutable commands : SMT.sexp list; (** Ack-style SMT commands, most recent first. *)
    mutable consistency : SMT.result option
      (** None means we don't know; Some Unknown means we know the SMT solver returned Unknown. *)
  }

let set_consistency consistency f = f.consistency <- consistency

let empty_solver_frame consistency = { commands = []; consistency }

type solver =
  { mutable smt_solver : SMT.solver; (** The SMT solver connection. *)
    cur_frame : solver_frame ref;
    prev_frames : solver_frame list ref;
      (** Push/pop model. Current frame, and previous frames. *)
    globals : Global.t;
    ctypes : int CTypeMap.t;
    ctypes_rev : Sctypes.t IntMap.t;
      (** Declarations for C types. Each C type is assigned a unique integer.
          Unlike previously, this mapping is fixed (constant) from the start. *)
    model_smt_solver : SMT.solver (* The SMT solver used for model evaluation. *)
  }

module Debug = struct
  let dump_frame (f : solver_frame) =
    let to_string = Sexplib.Sexp.to_string_hum in
    let append str doc = doc ^/^ !^str in
    Pp.separate_map hardline (fun cmd -> !^(to_string cmd)) f.commands
    |> append "+---------------------------------"


  let dump_solver solver =
    !^"\n|~~~~~~ Start Solver Dump ~~~~~~~|"
    ^/^ separate_map hardline dump_frame (!(solver.cur_frame) :: !(solver.prev_frames))
    ^/^ !^"|~~~~~~ End Solver Dump ~~~~~~~~~|"
end

let get_commands s =
  let frames = !(s.cur_frame) :: !(s.prev_frames) in
  List.rev (List.concat_map (fun f -> f.commands) frames)


let get_commands_with_pushes s =
  let cur_cmds = !(s.cur_frame).commands in
  let prev_cmds = List.map (fun f -> SMT.push 1 :: f.commands) !(s.prev_frames) in
  List.(rev (concat (cur_cmds :: prev_cmds)))


let debug_ack_command s cmd =
  try SMT.ack_command s.smt_solver cmd with
  | SMT.UnexpectedSolverResponse r ->
    debug 10 (lazy (!^"failed to ack:" ^/^ !^(Sexplib.Sexp.to_string_hum cmd)));
    debug 10 (lazy (Debug.dump_solver s));
    raise (SMT.UnexpectedSolverResponse r)


(** Start a new scope. *)
let push s =
  let cur_consistency = !(s.cur_frame).consistency in
  debug_ack_command s (SMT.push 1);
  s.prev_frames := !(s.cur_frame) :: !(s.prev_frames);
  s.cur_frame := empty_solver_frame cur_consistency


(** Return to the previous scope.  Assumes that there is a previous scope. *)
let pop s n =
  if n = 0 then
    ()
  else (
    debug_ack_command s (SMT.pop n);
    let rec drop count xs =
      match xs with
      | new_cur :: new_rest ->
        if count = 1 then (
          s.cur_frame := new_cur;
          s.prev_frames := new_rest)
        else
          drop (count - 1) new_rest
      | _ -> assert false
    in
    drop n !(s.prev_frames))


let num_scopes s = List.length !(s.prev_frames)

(** Do an ack_style command. These are logged. *)
let ack_command s cmd =
  debug_ack_command s cmd;
  let f = !(s.cur_frame) in
  f.commands <- cmd :: f.commands


(** Generate a fresh name *)
let fresh_name x = x ^ "_" ^ string_of_int (Sym.fresh_int ())

(* Note: CVC5 would have support for arbitrary tuples without declaring them. *)
module CN_Tuple = struct
  let base_arities = IntSet.of_list (List.init 16 Fun.id)

  let name arity = "cn_tuple_" ^ string_of_int arity

  let selector arity field =
    "cn_get_" ^ string_of_int field ^ "_of_" ^ string_of_int arity


  (** A tuple type with the given name *)
  let t tys =
    let arity = List.length tys in
    SMT.app_ (name arity) tys


  (** Declare a datatype for a tuple *)
  let declare s arities =
    List.iter
      (fun arity ->
         let name = name arity in
         let param i = "a" ^ string_of_int i in
         let params = List.init arity param in
         let field i = (selector arity i, SMT.atom (param i)) in
         let fields = List.init arity field in
         ack_command s (SMT.declare_datatype name params [ (name, fields) ]))
      arities


  (** Make a tuple value *)
  let con es =
    let arity = List.length es in
    SMT.app_ (name arity) es


  (** Get a field of a tuple *)
  let get arity field tup = SMT.app_ (selector arity field) [ tup ]
end

module CN_AllocId = struct
  (** The type to use for allocation ids *)
  let t () = if !use_vip then SMT.t_int else CN_Tuple.t []

  (** Parse an allocation id from an S-expression *)
  let from_sexp s = if !use_vip then SMT.to_z s else Z.zero

  (** Convert an allocation id to an S-expression *)
  let to_sexp s = if !use_vip then SMT.int_zk s else CN_Tuple.con []
end

module CN_Option = struct
  let name = "cn_option"

  let none_name = "cn_none"

  let some_name = "cn_some"

  let val_name = "cn_val"

  let t a = SMT.app_ name [ a ]

  let declare s =
    let a = SMT.atom "a" in
    ack_command
      s
      (SMT.declare_datatype
         name
         [ "a" ]
         [ (none_name, []); (some_name, [ (val_name, a) ]) ])


  let none elT = SMT.as_type (SMT.atom none_name) (t elT)

  let some x = SMT.app_ some_name [ x ]

  let is_some x = SMT.app_ ("is-" ^ some_name) [ x ]

  let val_ x = SMT.app_ val_name [ x ]
end

module CN_MemByte = struct
  let name = "mem_byte"

  let alloc_id_name = "alloc_id"

  let value_name = "value"

  let width = Memory.bits_per_byte

  let value_bt () =
    if !cnBV then
      BT.Bits (Unsigned, width)
    else
      Integer


  let value_type () =
    if !cnBV then
      SMT.t_bits width
    else
      SMT.t_int


  let value_const (z : Z.t) =
    if !cnBV then
      SMT.bv_k width z
    else
      SMT.int_zk z


  let alloc_id_value_name = "AiV"

  (** The name of the type *)
  let t = SMT.atom name

  (** Make an allocation ID & value pair *)
  let con ~alloc_id ~value = SMT.app_ alloc_id_value_name [ alloc_id; value ]

  let declare s =
    ack_command
      s
      (SMT.declare_datatype
         name
         []
         [ ( alloc_id_value_name,
             [ (alloc_id_name, CN_Option.t (CN_AllocId.t ()));
               (value_name, value_type ())
             ] )
         ])
end

module CN_Pointer = struct
  let name = "pointer"

  let null_name = "NULL"

  let alloc_id_addr_name = "AiA"

  let alloc_id_name = "alloc_id"

  let addr_name = "addr"

  let width () = snd (Option.get (BT.is_bits_bt Memory.uintptr_bt))

  let addr_type () =
    if !cnBV then
      SMT.t_bits (width ())
    else
      SMT.t_int


  let addr_const (k : Z.t) =
    if !cnBV then
      SMT.bv_k (width ()) k
    else
      SMT.int_zk k


  (** The name of the pointer type *)
  let t = SMT.atom name

  (** Using a match is more robust to changes in the pointer representation,
      i.e. adding a [functpr] constructor. *)
  let match_ptr scrutinee ~null_case ~alloc_id_addr_case =
    SMT.(
      match_datatype
        scrutinee
        [ (PCon (null_name, []), null_case);
          ( PCon (alloc_id_addr_name, [ alloc_id_name; addr_name ]),
            alloc_id_addr_case
              ~alloc_id:(SMT.atom alloc_id_name)
              ~addr:(SMT.atom addr_name) )
        ])


  let ptr_shift_name = "ptr_shift"

  (* TODO: this should probably be renamed to something like raw_addr_to_ptr_name *)
  let addr_to_ptr_name = "addr_to_ptr"

  let addr_of_name = "addr_of"

  (** Make a null pointer value *)
  let con_null = SMT.app_ null_name []

  (** Make an allocation ID & address pair pointer value *)
  let con_aia ~alloc_id ~addr = SMT.app_ alloc_id_addr_name [ alloc_id; addr ]

  let declare s =
    List.iter
      (ack_command s)
      [ SMT.declare_datatype
          name
          []
          [ (null_name, []);
            ( alloc_id_addr_name,
              [ (alloc_id_name, CN_AllocId.t ()); (addr_name, addr_type ()) ] )
          ];
        SMT.define_fun
          ptr_shift_name
          [ ("p", t); ("offset", addr_type ()) ]
          t
          (con_aia
             ~alloc_id:(SMT.app_ alloc_id_name [ SMT.atom "p" ])
             ~addr:
               (let addr = SMT.app_ addr_name [ SMT.atom "p" ] in
                if !cnBV then
                  SMT.bv_add addr (SMT.atom "offset")
                else
                  SMT.num_add addr (SMT.atom "offset")));
        (* TODO: these do not behave the same unless the typing rules have bounds checks *)
        SMT.define_fun
          addr_to_ptr_name
          [ ("bits", addr_type ()); ("alloc_id", CN_AllocId.t ()) ]
          t
          (SMT.ite
             (SMT.eq (SMT.atom "bits") (addr_const Z.zero))
             con_null
             (con_aia ~addr:(SMT.atom "bits") ~alloc_id:(SMT.atom "alloc_id")));
        SMT.define_fun
          addr_of_name
          [ ("p", t) ]
          (addr_type ())
          (match_ptr
             (SMT.atom "p")
             ~null_case:(addr_const Z.zero)
             ~alloc_id_addr_case:(fun ~alloc_id:_ ~addr -> addr))
      ]


  let ptr_shift ~ptr ~offset = SMT.app_ ptr_shift_name [ ptr; offset ]

  let addr_alloc_id ~addr ~allocid = con_aia ~addr ~alloc_id:allocid

  let alloc_id_of ~ptr = SMT.app_ alloc_id_name [ ptr ]

  let addr_to_ptr ~addr ~alloc_id = SMT.app_ addr_to_ptr_name [ addr; alloc_id ]

  let addr_of ~ptr = SMT.app_ addr_of_name [ ptr ]
end

module CN_List = struct
  let name = "cn_list"

  let nil_name = "cn_nil"

  let cons_name = "cn_cons"

  let head_name = "cn_head"

  let tail_name = "cn_tail"

  let t a = SMT.app_ name [ a ]

  let declare s =
    let a = SMT.atom "a" in
    ack_command
      s
      (SMT.declare_datatype
         name
         [ "a" ]
         [ (nil_name, []); (cons_name, [ (head_name, a); (tail_name, t a) ]) ])


  let nil elT = SMT.as_type (SMT.atom nil_name) (t elT)

  let cons x xs = SMT.app_ cons_name [ x; xs ]

  let head xs = SMT.app_ head_name [ xs ]

  let tail xs = SMT.app_ tail_name [ xs ]
end

(** {1 Type to SMT} *)

(** Translate a base type to SMT *)
let rec translate_base_type = function
  | BT.Unit -> CN_Tuple.t []
  | Bool -> SMT.t_bool
  | Integer -> SMT.t_int
  | MemByte -> CN_MemByte.t
  | Bits (_, n) -> SMT.t_bits n
  | Real -> SMT.t_real
  | Loc () -> CN_Pointer.t
  | Alloc_id -> CN_AllocId.t ()
  | CType -> SMT.t_int
  | List bt -> CN_List.t (translate_base_type bt)
  | Set bt -> SMT.t_set (translate_base_type bt)
  | Map (k, v) -> SMT.t_array (translate_base_type k) (translate_base_type v)
  | Tuple bts -> CN_Tuple.t (List.map translate_base_type bts)
  | Struct tag -> SMT.atom (CN_Names.struct_name tag)
  | Datatype tag -> SMT.atom (CN_Names.datatype_name tag)
  | Option bt -> CN_Option.t (translate_base_type bt)
  | Record members -> translate_base_type (Tuple (List.map snd members))


(** {1 SMT to Term} *)

(** Translate an SMT value to a CN term *)
let rec get_ivalue gs ctys bt sexp =
  IT (get_value gs ctys bt sexp, bt, Cerb_location.unknown)


and get_value gs ctys bt (sexp : SMT.sexp) =
  match bt with
  | BT.Unit -> Const Unit
  | Bool -> Const (Bool (SMT.to_bool sexp))
  | Integer -> Const (Z (SMT.to_z sexp))
  | Bits (sign, n) ->
    let signed = BT.(equal_sign sign Signed) in
    Const (Bits ((sign, n), SMT.to_bits n signed sexp))
  | Real -> Const (Q (SMT.to_q sexp))
  | MemByte ->
    (match SMT.to_con sexp with
     | con, [ salloc_id; svalue ] when String.equal con CN_MemByte.alloc_id_value_name ->
       let alloc_id =
         match get_value gs ctys (Option Alloc_id) salloc_id with
         | CN_None _ -> None
         | CN_Some (IT (Const (Alloc_id z), _, _)) -> Some z
         | _ -> failwith "Memory byte alloc ID has wrong type"
       in
       let value =
         match get_value gs ctys (CN_MemByte.value_bt ()) svalue with
         | Const (Bits (_, z)) -> z
         | Const (Z z) -> z
         | _ -> failwith "Memory byte value has wrong type"
       in
       Const (MemByte { alloc_id; value })
     | _ -> failwith "MemByte")
  | Loc () ->
    (match SMT.to_con sexp with
     | con, [] when String.equal con CN_Pointer.null_name -> Const Null
     | con, [ sbase; saddr ] when String.equal con CN_Pointer.alloc_id_addr_name ->
       let base = CN_AllocId.from_sexp sbase in
       let addr =
         match get_value gs ctys Memory.uintptr_bt saddr with
         | Const (Bits (_, z)) -> z
         | Const (Z z) -> z
         | _ -> failwith "Pointer value has wrong type"
       in
       Const (Pointer { alloc_id = base; addr })
     | _ -> failwith "Loc")
  | Alloc_id -> Const (Alloc_id (CN_AllocId.from_sexp sexp))
  | CType ->
    let n = Z.to_int (SMT.to_z sexp) in
    Const (CType_const (IntMap.find n ctys))
  | List elT ->
    (match SMT.to_con sexp with
     | con, [] when String.equal con CN_List.nil_name -> Nil elT
     | con, [ h; t ] when String.equal con CN_List.cons_name ->
       Cons (get_ivalue gs ctys elT h, get_ivalue gs ctys bt t)
     | _ -> failwith "List")
  | Set _bt -> Const (Default bt) (* FIXME *)
  | Map (kt, vt) ->
    let els, dflt = SMT.to_array sexp in
    let base = MapConst (kt, get_ivalue gs ctys vt dflt) in
    let add_el (k, v) a =
      MapSet
        ( IT (a, bt, Cerb_location.unknown),
          get_ivalue gs ctys kt k,
          get_ivalue gs ctys vt v )
    in
    List.fold_right add_el els base
  | Tuple bts ->
    let _con, vals = SMT.to_con sexp in
    Tuple (List.map2 (get_ivalue gs ctys) bts vals)
  | Struct tag ->
    let _con, vals = SMT.to_con sexp in
    let pieces, _fam = Sym.Map.find tag gs.struct_decls in
    let fields = List.filter_map (fun x -> x.Memory.member_or_padding) pieces in
    let mk_field (l, t) v = (l, get_ivalue gs ctys (Memory.bt_of_sct t) v) in
    Struct (tag, List.map2 mk_field fields vals)
  | Datatype tag ->
    let con, vals = SMT.to_con sexp in
    let cons = (Sym.Map.find tag gs.datatypes).constrs in
    let do_con c =
      let fields = (Sym.Map.find c gs.datatype_constrs).params in
      let mk_field (l, t) v = (l, get_ivalue gs ctys t v) in
      Constructor (c, List.map2 mk_field fields vals)
    in
    let try_con c =
      if String.equal con (CN_Names.datatype_con_name c) then
        Some (do_con c)
      else
        None
    in
    (match List.find_map try_con cons with
     | Some yes -> yes
     | None -> failwith "Missing constructor")
  | Record members ->
    let _con, vals = SMT.to_con sexp in
    let mk_field (l, bt) e = (l, get_ivalue gs ctys bt e) in
    Record (List.map2 mk_field members vals)
  | Option bt ->
    (match SMT.to_con sexp with
     | con, [ svalue ] when String.equal con CN_Option.some_name ->
       CN_Some (get_ivalue gs ctys bt svalue)
     | con, [] when String.equal con CN_Option.none_name -> CN_None bt
     | "as", [ Sexplib.Sexp.Atom con; _ ] when String.equal con CN_Option.none_name ->
       CN_None bt
     | _ -> failwith (Sexplib.Sexp.to_string_hum sexp ^ " -- option is not some or none"))


(** {1 Term to SMT} *)

(** Translate a constant to SMT *)
let translate_const s co =
  match co with
  | Z z -> SMT.int_zk z
  | Bits ((_, w), z) -> SMT.bv_k w z
  | Q q -> SMT.real_k q
  | MemByte b ->
    let alloc_id =
      match b.alloc_id with
      | None -> CN_Option.none (CN_AllocId.t ())
      | Some z -> CN_Option.some (CN_AllocId.to_sexp z)
    in
    CN_MemByte.(con ~alloc_id ~value:(value_const b.value))
  | Pointer p ->
    CN_Pointer.(
      con_aia ~alloc_id:(CN_AllocId.to_sexp p.alloc_id) ~addr:(addr_const p.addr))
  | Alloc_id z -> CN_AllocId.to_sexp z
  | Bool b -> SMT.bool_k b
  | Unit -> SMT.atom (CN_Tuple.name 0)
  | Null -> CN_Pointer.con_null
  | CType_const ct -> SMT.int_k (CTypeMap.find ct s.ctypes)
  | Default t -> CN_Option.val_ (CN_Option.none (translate_base_type t))


(** Casting between bit-vector types *)
let bv_cast ~to_ ~from x =
  let bits_info bt =
    match BT.is_bits_bt bt with
    | Some (sign, sz) -> (BT.equal_sign sign BT.Signed, sz)
    | None -> failwith ("mk_bv_cast: non-bv type: " ^ Pp.plain (BT.pp bt))
  in
  let _to_signed, to_sz = bits_info to_ in
  let from_signed, from_sz = bits_info from in
  match () with
  | _ when to_sz = from_sz -> x
  | _ when to_sz < from_sz -> SMT.bv_extract (to_sz - 1) 0 x
  | _ when from_signed -> SMT.bv_sign_extend (to_sz - from_sz) x
  | _ -> SMT.bv_zero_extend (to_sz - from_sz) x


(** [bv_clz rw w e] counts the leading zeroes in [e], which should
    be a bit-vector of width [w].  The result is a bit-vector of width [rw].
    Note that this duplicates [e]. *)
let bv_clz result_w =
  let result k = SMT.bv_k result_w k in
  let eq_0 w e = SMT.eq e (SMT.bv_k w Z.zero) in
  let rec count w e =
    if w = 1 then
      SMT.ite (eq_0 w e) (result Z.one) (result Z.zero)
    else (
      let top_w = w / 2 in
      let bot_w = w - top_w in
      let top = SMT.bv_extract (w - 1) (w - top_w) e in
      let bot = SMT.bv_extract (bot_w - 1) 0 e in
      SMT.ite
        (eq_0 top_w top)
        (SMT.bv_add (count bot_w bot) (result (Z.of_int top_w)))
        (count top_w top))
  in
  count


(** [bv_ctz rw w e] counts the tailing zeroes in [e], which should
    be a bit-vector of width [w].  The result is a bit-vector of width [rw].
    Note that this duplicates [e]. *)
let bv_ctz result_w =
  let result k = SMT.bv_k result_w k in
  let eq_0 w e = SMT.eq e (SMT.bv_k w Z.zero) in
  let rec count w e =
    if w = 1 then
      SMT.ite (eq_0 w e) (result Z.one) (result Z.zero)
    else (
      let top_w = w / 2 in
      let bot_w = w - top_w in
      let top = SMT.bv_extract (w - 1) (w - top_w) e in
      let bot = SMT.bv_extract (bot_w - 1) 0 e in
      SMT.ite
        (eq_0 bot_w bot)
        (SMT.bv_add (count top_w top) (result (Z.of_int bot_w)))
        (count bot_w bot))
  in
  count


(** Translate a CN term to SMT *)
let rec translate_term s iterm =
  let loc = get_loc iterm in
  let struct_decls = s.globals.struct_decls in
  let maybe_name e k =
    if SMT.is_atom e then
      k e
    else (
      let x = fresh_name CN_Names.named_expr_name in
      SMT.let_ [ (x, e) ] (k (SMT.atom x)))
  in
  let default bt =
    let here = Locations.other __LOC__ in
    translate_term s (MT.default_ bt here)
  in
  match get_term iterm with
  | Const c -> translate_const s c
  | Sym x -> SMT.atom (CN_Names.fn_name x)
  | Unop (op, e1) ->
    (match op with
     | BW_FFS ->
       (* NOTE: This desugaring duplicates e1 *)
       let intl i = MT.int_lit_ i (get_bt e1) loc in
       translate_term
         s
         (ite_
            (eq_ (e1, intl 0) loc, intl 0, add_ (arith_unop BW_CTZ e1 loc, intl 1) loc)
            loc)
     | BW_FLS ->
       (* copying and adjusting BW_FFS rule *)
       (* NOTE: This desugaring duplicates e1 *)
       let sz = match get_bt e1 with Bits (_sign, n) -> n | _ -> assert false in
       let intl i = int_lit_ i (get_bt e1) loc in
       translate_term
         s
         (ite_
            (eq_ (e1, intl 0) loc, intl 0, sub_ (intl sz, arith_unop BW_CLZ e1 loc) loc)
            loc)
     | Not -> SMT.bool_not (translate_term s e1)
     | Abs ->
       (match get_bt iterm with
        | Integer | Real -> SMT.num_abs (translate_term s e1)
        | _ -> failwith (__LOC__ ^ ":Unop (Abs, _)"))
     | Negate ->
       (match get_bt iterm with
        | BT.Bits _ -> SMT.bv_neg (translate_term s e1)
        | BT.Integer | BT.Real -> SMT.num_neg (translate_term s e1)
        | _ -> failwith (__LOC__ ^ ":Unop (Negate, _)"))
     | BW_Compl ->
       (match get_bt iterm with
        | BT.Bits _ -> SMT.bv_compl (translate_term s e1)
        | BT.Integer -> translate_term s (sub_ (negate e1 loc, int_ 1 loc) loc)
        | _ -> failwith (__LOC__ ^ ":Unop (BW_Compl, _)"))
     | BW_CLZ ->
       (match get_bt iterm with
        | BT.Bits (_, w) -> maybe_name (translate_term s e1) (bv_clz w w)
        | _ -> failwith "solver: BW_CLZ_NoSMT: not a bitwise type")
     | BW_CTZ ->
       (match get_bt iterm with
        | BT.Bits (_, w) -> maybe_name (translate_term s e1) (bv_ctz w w)
        | _ -> failwith "solver: BW_CTZ_NoSMT: not a bitwise type"))
  | Binop (op, e1, e2) ->
    let s1 = translate_term s e1 in
    let s2 = translate_term s e2 in
    (* binary uninterpreted function, same type for arguments and result. *)
    let uninterp_same_type k =
      let bt = get_bt iterm in
      SMT.app (Atom (k bt)) [ s1; s2 ]
    in
    (match op with
     | And -> SMT.bool_and s1 s2
     | Or -> SMT.bool_or s1 s2
     | Implies -> SMT.bool_implies s1 s2
     | Add ->
       (match get_bt iterm with
        | BT.Bits _ -> SMT.bv_add s1 s2
        | BT.Integer | BT.Real -> SMT.num_add s1 s2
        | _ -> failwith "Add")
     | Sub ->
       (match get_bt iterm with
        | BT.Bits _ -> SMT.bv_sub s1 s2
        | BT.Integer | BT.Real -> SMT.num_sub s1 s2
        | _ -> failwith "Sub")
     | Mul ->
       (match get_bt iterm with
        | BT.Bits _ -> SMT.bv_mul s1 s2
        | BT.Real -> SMT.num_mul s1 s2
        | BT.Integer when T.constant e1 || T.constant e2 || !always_interp ->
          SMT.num_mul s1 s2
        | BT.Integer -> uninterp_same_type CN_Names.mul
        | _ -> failwith "Mul")
     | Div ->
       (match get_bt iterm with
        | BT.Bits (BT.Signed, _) -> SMT.bv_sdiv s1 s2
        | BT.Bits (BT.Unsigned, _) -> SMT.bv_udiv s1 s2
        | BT.Real -> SMT.num_div s1 s2
        | BT.Integer when T.constant e2 || !always_interp -> SMT.num_div s1 s2
        | BT.Integer -> uninterp_same_type CN_Names.div
        | _ -> failwith "Div")
     | Exp ->
       (match (get_num_z e1, get_num_z e2) with
        | Some z1, Some z2 when Z.fits_int z2 && Z.geq z2 Z.zero ->
          translate_term s (num_lit_ (Z.pow z1 (Z.to_int z2)) (get_bt e1) loc)
        (* | _, _ when !always_interp -> SMT.num_exp s1 s2 *)
        | _ -> uninterp_same_type CN_Names.exp)
     | Rem ->
       (match get_bt iterm with
        | BT.Bits (BT.Signed, _) -> SMT.bv_srem s1 s2
        | BT.Bits (BT.Unsigned, _) -> SMT.bv_urem s1 s2
        | BT.Integer when T.constant e2 || !always_interp ->
          SMT.num_rem s1 s2 (* CVC5 ?? *)
        | BT.Integer -> uninterp_same_type CN_Names.rem
        | _ -> failwith "Rem")
     | Mod ->
       (match get_bt iterm with
        | BT.Bits (BT.Signed, _) -> SMT.bv_smod s1 s2
        | BT.Bits (BT.Unsigned, _) -> SMT.bv_urem s1 s2
        | BT.Integer when T.constant e2 || !always_interp -> SMT.num_mod s1 s2
        | BT.Integer -> uninterp_same_type CN_Names.mod'
        | _ -> failwith "Mod")
     | BW_Xor ->
       (match get_bt iterm with
        | BT.Bits _ -> SMT.bv_xor s1 s2
        | BT.Integer -> uninterp_same_type CN_Names.bw_xor
        | _ -> failwith "BW_Xor")
     | BW_And ->
       (match get_bt iterm with
        | BT.Bits _ -> SMT.bv_and s1 s2
        | BT.Integer -> uninterp_same_type CN_Names.bw_and
        | _ -> failwith "BW_And")
     | BW_Or ->
       (match get_bt iterm with
        | BT.Bits _ -> SMT.bv_or s1 s2
        | BT.Integer -> uninterp_same_type CN_Names.bw_or
        | _ -> failwith "BW_Or")
     (* Shift amount should be positive? *)
     | ShiftLeft ->
       (match get_bt iterm with
        | BT.Bits _ -> SMT.bv_shl s1 s2
        | BT.Integer -> translate_term s MT.(mul_ (e1, exp_ (int_ 2 loc, e2) loc) loc)
        | _ -> failwith "ShiftLeft")
     (* Amount should be positive? *)
     | ShiftRight ->
       (match get_bt iterm with
        | BT.Bits (BT.Signed, _) -> SMT.bv_ashr s1 s2
        | BT.Bits (BT.Unsigned, _) -> SMT.bv_lshr s1 s2
        | BT.Integer -> translate_term s MT.(div_ (e1, exp_ (int_ 2 loc, e2) loc) loc)
        | _ -> failwith "ShiftRight")
     | BW_CLZ_Z ->
       (match get_bt iterm with
        | Integer -> uninterp_same_type CN_Names.bw_clz_z
        | _ -> failwith "BW_CLZ_Z")
     | BW_CTZ_Z ->
       (match get_bt iterm with
        | Integer -> uninterp_same_type CN_Names.bw_ctz_z
        | _ -> failwith "BW_CTZ_Z")
     | BW_FFS_Z ->
       (* Copying and adjusting the bitvector version. *)
       (* NOTE: This desugaring duplicates e1 *)
       (match get_bt iterm with
        | Integer ->
          let int_ i = int_ i loc in
          translate_term
            s
            (ite_
               ( eq_ (e1, int_ 0) loc,
                 int_ 0,
                 add_ (arith_binop BW_CTZ_Z (e1, e2) loc, int_ 1) loc )
               loc)
        | _ -> failwith "BW_FFS_Z")
     | BW_FLS_Z ->
       (* Copying and adjusting the bitvector version. *)
       (* NOTE: This desugaring duplicates e1 *)
       (match get_bt iterm with
        | Integer ->
          let int_ i = int_ i loc in
          translate_term
            s
            (ite_
               ( eq_ (e1, int_ 0) loc,
                 int_ 0,
                 sub_ (e2, arith_binop BW_CLZ_Z (e1, e2) loc) loc )
               loc)
        | _ -> failwith "BW_FLS_Z")
     | LT ->
       (match get_bt e1 with
        | BT.Bits (BT.Signed, _) -> SMT.bv_slt s1 s2
        | BT.Bits (BT.Unsigned, _) -> SMT.bv_ult s1 s2
        | BT.Integer | BT.Real -> SMT.num_lt s1 s2
        | _ -> failwith "LT")
     | LE ->
       (match get_bt e1 with
        | BT.Bits (BT.Signed, _) -> SMT.bv_sleq s1 s2
        | BT.Bits (BT.Unsigned, _) -> SMT.bv_uleq s1 s2
        | BT.Integer | BT.Real -> SMT.num_leq s1 s2
        | ty ->
          Pp.print stdout (!^"LE" ^^^ BT.pp ty);
          failwith "LE")
     (* NOTE: duplicates terms *)
     | Min -> translate_term s (ite_ (le_ (e1, e2) loc, e1, e2) loc)
     (* NOTE: duplicates terms *)
     | Max -> translate_term s (ite_ (ge_ (e1, e2) loc, e1, e2) loc)
     | EQ -> SMT.eq s1 s2
     | LTPointer ->
       let uintptr_cast = cast_ Memory.uintptr_bt in
       translate_term s (lt_ (uintptr_cast e1 loc, uintptr_cast e2 loc) loc)
     | LEPointer ->
       let uintptr_cast = cast_ Memory.uintptr_bt in
       translate_term s (le_ (uintptr_cast e1 loc, uintptr_cast e2 loc) loc)
     | SetUnion -> SMT.set_union s.smt_solver.config.exts s1 s2
     | SetIntersection -> SMT.set_intersection s.smt_solver.config.exts s1 s2
     | SetDifference -> SMT.set_difference s.smt_solver.config.exts s1 s2
     | SetMember -> SMT.set_member s.smt_solver.config.exts s1 s2
     | Subset -> SMT.set_subset s.smt_solver.config.exts s1 s2)
  | ITE (b, e1, e2) ->
    SMT.ite (translate_term s b) (translate_term s e1) (translate_term s e2)
  | EachI ((i1, (x, bt), i2), t) ->
    let rec aux i =
      if i <= i2 then (
        let su = Terms.Normal.make_subst [ (x, num_lit_ (Z.of_int i) bt loc) ] in
        let t1 = Terms.Normal.subst su t in
        if i = i2 then t1 else MT.and2_ (t1, aux (i + 1)) loc)
      else
        failwith "EachI"
    in
    if i1 > i2 then
      translate_term s (MT.bool_ true loc)
    else
      translate_term s (aux i1)
  (* Tuples *)
  | Tuple es -> CN_Tuple.con (List.map (translate_term s) es)
  | NthTuple (n, e1) ->
    (match get_bt e1 with
     | Tuple ts -> CN_Tuple.get (List.length ts) n (translate_term s e1)
     | _ -> failwith "NthTuple: not a tuple")
  (* Structs *)
  (* assumes that the fileds are in the correct order *)
  | Struct (tag, fields) ->
    let con = CN_Names.struct_con_name tag in
    let field (_, e) = translate_term s e in
    SMT.app_ con (List.map field fields)
  | StructMember (e1, f) ->
    SMT.app_ (CN_Names.struct_field_name f) [ translate_term s e1 ]
  | StructUpdate ((t, member), v) ->
    let tag = BT.struct_bt (get_bt t) in
    let layout = Sym.Map.find tag struct_decls in
    let members, _fam = Memory.struct_member_types layout in
    let str =
      List.map
        (fun (member', sct) ->
           let value =
             if Id.equal member member' then
               v
             else
               member_ ~member_bt:(Memory.bt_of_sct sct) (t, member') loc
           in
           (member', value))
        members
    in
    translate_term s (struct_ (tag, str) loc)
  | OffsetOf (tag, member) ->
    let su = Option.get (Global.get_struct_or_union_decl s.globals tag) in
    let v =
      match su with
      | `Struct decl -> Option.get (Memory.struct_member_offset decl member)
      | `Union _decl -> 0
    in
    translate_term s (int_lit_ v (get_bt iterm) loc)
  (* Records *)
  | Record members ->
    let field (_, e) = translate_term s e in
    CN_Tuple.con (List.map field members)
  | RecordMember (e1, f) ->
    (match get_bt e1 with
     | Record members ->
       let check (x, _) = Id.equal f x in
       let arity = List.length members in
       (match List.find_index check members with
        | Some n -> CN_Tuple.get arity n (translate_term s e1)
        | None -> failwith "Missing record field.")
     | _ -> failwith "RecordMemmber")
  | RecordUpdate ((t, member), v) ->
    let members = BT.record_bt (get_bt t) in
    let str =
      List.map
        (fun (member', bt) ->
           let value =
             if Id.equal member member' then
               v
             else
               IT (RecordMember (t, member'), bt, loc)
           in
           (member', value))
        members
    in
    translate_term s (IT (Record str, get_bt t, loc))
  | MemberShift (t, tag, member) ->
    CN_Pointer.ptr_shift
      ~ptr:(translate_term s t)
      ~offset:(translate_term s (IT (OffsetOf (tag, member), Memory.uintptr_bt, loc)))
  | ArrayShift { base; ct; index } ->
    CN_Pointer.ptr_shift
      ~ptr:(translate_term s base)
      ~offset:
        (let el_size = int_lit_ (Memory.size_of_ctype ct) Memory.uintptr_bt loc in
         translate_term s (mul_ (el_size, index) loc))
  | AddrAllocId { addr; allocid } ->
    CN_Pointer.addr_alloc_id
      ~allocid:(translate_term s allocid)
      ~addr:(translate_term s addr)
  | HasAllocId loc -> SMT.is_con CN_Pointer.alloc_id_addr_name (translate_term s loc)
  (* Lists *)
  | Nil bt -> CN_List.nil (translate_base_type bt)
  | Cons (e1, e2) -> CN_List.cons (translate_term s e1) (translate_term s e2)
  | Head e1 -> CN_List.head (translate_term s e1)
  | Tail e1 -> CN_List.tail (translate_term s e1)
  | SizeOf ct ->
    translate_term s (MT.int_lit_ (Memory.size_of_ctype ct) (get_bt iterm) loc)
  | Representable (ct, t) -> translate_term s (representable struct_decls ct t loc)
  | Good (ct, t) -> translate_term s (good_value struct_decls ct t loc)
  | FromBytes (ct, t) ->
    translate_term s (from_bytes_value loc struct_decls (tuple_components loc t) ct)
  | FromBytesInit (ct, t) ->
    translate_term s (from_bytes_fp_init loc struct_decls (tuple_components loc t) ct)
  | FromBytesGood (ct, t) ->
    translate_term s (from_bytes_fp_good loc struct_decls (tuple_components loc t) ct)
  | Aligned t ->
    let addr = addr_ t.t loc in
    assert (BT.equal (get_bt addr) (get_bt t.align));
    translate_term s (divisible_ (addr, t.align) loc)
  (* Maps *)
  | MapConst (bt, e1) ->
    let kt = translate_base_type bt in
    let vt = translate_base_type (get_bt e1) in
    SMT.arr_const kt vt (translate_term s e1)
  | MapSet (mp, k, v) ->
    SMT.arr_store (translate_term s mp) (translate_term s k) (translate_term s v)
  | MapGet (mp, k) -> SMT.arr_select (translate_term s mp) (translate_term s k)
  | MapDef _ -> failwith "MapDef"
  | Apply (fn, args) ->
    SMT.(app (atom (CN_Names.fn_name fn)) (List.map (translate_term s) args))
  | Let ((x, e1), e2) ->
    let se1 = translate_term s e1 in
    let se2 = translate_term s e2 in
    SMT.let_ [ (CN_Names.fn_name x, se1) ] se2
  (* Datatypes *)
  (* Assumes the fields are in the correct order *)
  | Constructor (c, fields) ->
    let con = CN_Names.datatype_con_name c in
    let field (_, e) = translate_term s e in
    SMT.app_ con (List.map field fields)
    (* CN supports nested patterns, while SMTLIB does not, so we compile patterns to a
       optional predicate, and defined variables. *)
  | Match (e1, alts) ->
    let rec match_pat v (Pat (pat, _, _)) =
      match pat with
      | PSym x -> (None, [ (CN_Names.fn_name x, v) ])
      | PWild -> (None, [])
      | PConstructor (c, fs) ->
        let field (f, nested) =
          let new_v = SMT.app_ (CN_Names.datatype_field_name f) [ v ] in
          match_pat new_v nested
        in
        let conds, defs = List.split (List.map field fs) in
        let nested_cond = SMT.bool_ands (List.filter_map (fun x -> x) conds) in
        let cname = CN_Names.datatype_con_name c in
        let cond = SMT.bool_and (SMT.is_con cname v) nested_cond in
        (Some cond, List.concat defs)
    in
    let rec do_alts v alts =
      match alts with
      | [] -> translate_term s (default_ (get_bt iterm) loc)
      | (pat, rhs) :: more ->
        let mb_cond, binds = match_pat v pat in
        let k = SMT.let_ binds (translate_term s rhs) in
        (match mb_cond with Some cond -> SMT.ite cond k (do_alts v more) | None -> k)
    in
    let x = fresh_name "match" in
    SMT.let_ [ (x, translate_term s e1) ] (do_alts (SMT.atom x) alts)
  (* Casts *)
  | WrapI (_ity, _arg) ->
    failwith "todo: remove WrapI"
    (* bv_cast *)
    (*   ~to_:(Memory.bt_of_sct (Sctypes.Integer ity)) *)
    (*   ~from:(get_bt arg) *)
    (*   (translate_term s arg) *)
  | Cast (cbt, t) ->
    let smt_term = translate_term s t in
    (match (get_bt t, cbt) with
     | Bits _, Loc () ->
       assert !cnBV;
       let addr =
         if BT.equal (get_bt t) Memory.uintptr_bt then
           smt_term
         else
           bv_cast ~to_:Memory.uintptr_bt ~from:(get_bt t) smt_term
       in
       CN_Pointer.addr_to_ptr ~addr ~alloc_id:(default Alloc_id)
     | Integer, Loc () ->
       (* copied and simplified from above *)
       assert (not !cnBV);
       let addr = smt_term in
       CN_Pointer.addr_to_ptr ~addr ~alloc_id:(default Alloc_id)
     | Loc (), Bits _ ->
       assert !cnBV;
       let maybe_cast x =
         if BT.equal cbt Memory.uintptr_bt then
           x
         else
           bv_cast ~to_:cbt ~from:Memory.uintptr_bt x
       in
       maybe_cast (CN_Pointer.addr_of ~ptr:smt_term)
     | Loc (), Integer ->
       (* copied and simplified from above *)
       assert (not !cnBV);
       CN_Pointer.addr_of ~ptr:smt_term
     | Loc (), Alloc_id -> CN_Pointer.alloc_id_of ~ptr:smt_term
     | MemByte, Bits _ ->
       assert !cnBV;
       let maybe_cast x =
         if BT.equal cbt (BT.Bits (Unsigned, 8)) then
           x
         else
           bv_cast ~to_:cbt ~from:(BT.Bits (Unsigned, 8)) x
       in
       maybe_cast (SMT.app_ CN_MemByte.value_name [ smt_term ])
     | MemByte, Integer ->
       (* copied and simplified from above *)
       assert (not !cnBV);
       SMT.app_ CN_MemByte.value_name [ smt_term ]
     | MemByte, Option Alloc_id -> SMT.app_ CN_MemByte.alloc_id_name [ smt_term ]
     | Real, Integer -> SMT.real_to_int smt_term
     | Integer, Real -> SMT.int_to_real smt_term
     | Bits _, Bits _ -> bv_cast ~to_:cbt ~from:(get_bt t) smt_term
     (* TODO: may have to eventually add bv/integer casts *)
     | _ -> assert false)
  | CN_None t -> CN_Option.none (translate_base_type t)
  | CN_Some t -> CN_Option.some (translate_term s t)
  | IsSome t -> CN_Option.is_some (translate_term s t)
  | GetOpt t -> CN_Option.val_ (translate_term s t)


let declare_fun s name args_bts res_bt =
  let sname = CN_Names.fn_name name in
  let args_ts = List.map translate_base_type args_bts in
  let res_t = translate_base_type res_bt in
  ack_command s (SMT.declare_fun sname args_ts res_t)


let define_fun s name arg_binders res_bt body =
  let sname = CN_Names.fn_name name in
  let mk_arg (sym, bt) = (CN_Names.fn_name sym, translate_base_type bt) in
  let args = List.map mk_arg arg_binders in
  let ret_t = translate_base_type res_bt in
  ack_command s (SMT.define_fun sname args ret_t (translate_term s body))


let declare_variable solver (sym, bt) = declare_fun solver sym [] bt

(** {1 Solver Initialization} *)

module CN_Datatypes = struct
  (** Declare a group of (possibly) mutually recursive datatypes *)
  let declare_datatype_group s names =
    let mk_con_field (l, t) = (CN_Names.datatype_field_name l, translate_base_type t) in
    let mk_con c =
      let ci = Sym.Map.find c s.globals.datatype_constrs in
      (CN_Names.datatype_con_name c, List.map mk_con_field ci.params)
    in
    let cons (info : BT.dt_info) = List.map mk_con info.constrs in
    let to_smt (x : Sym.t) =
      let info = Sym.Map.find x s.globals.datatypes in
      (CN_Names.datatype_name x, [], cons info)
    in
    ack_command s (SMT.declare_datatypes (List.map to_smt names))


  let declare s =
    List.iter (declare_datatype_group s) (Option.get s.globals.datatype_order)
end

(** Declare a struct type and all struct types that it depends on.
    The `done_struct` keeps track of which structs we've already declared. *)
module CN_Structs = struct
  let rec declare_struct s done_struct name ((pieces, _fam) : Memory.struct_layout) =
    let mp = !done_struct in
    if Sym.Set.mem name mp then
      ()
    else (
      done_struct := Sym.Set.add name mp;
      let mk_field (l, t) =
        let rec declare_nested ty =
          match ty with
          | BT.Struct name' ->
            let decl = Sym.Map.find name' s.globals.struct_decls in
            declare_struct s done_struct name' decl
          | Map (_, el) -> declare_nested el
          | _ -> ()
        in
        let ty = Memory.bt_of_sct t in
        declare_nested ty;
        (CN_Names.struct_field_name l, translate_base_type ty)
      in
      let mk_piece (x : Memory.struct_piece) = Option.map mk_field x.member_or_padding in
      ack_command
        s
        (SMT.declare_datatype
           (CN_Names.struct_name name)
           []
           [ (CN_Names.struct_con_name name, List.filter_map mk_piece pieces) ]))


  let declare s =
    let done_structs = ref Sym.Set.empty in
    Sym.Map.iter (declare_struct s done_structs) s.globals.struct_decls
end

module CN_Functions = struct
  let declare_arith_uf_functions s =
    let bit_bts_of_size sz = BT.[ Bits (Signed, sz); Bits (Unsigned, sz) ] in
    let sizes = [ 8; 16; 32; 64; 128 ] in
    (* as currently supported in the CN parser *)
    let bit_bts = List.concat_map bit_bts_of_size sizes in
    let bts = BT.Integer :: bit_bts in
    let declare_per_bt fn bt =
      let t = translate_base_type bt in
      ack_command s (SMT.declare_fun (fn bt) [ t; t ] t)
    in
    let declare fn = List.iter (declare_per_bt fn) bts in
    List.iter declare CN_Names.to_declare


  let declare_or_define_function s fn =
    let def = Sym.Map.find fn s.globals.logical_functions in
    match def.body with
    | Uninterp | Rec_Def _ -> declare_fun s fn (List.map snd def.args) def.return_bt
    | Def body -> define_fun s fn def.args def.return_bt body


  let declare_function_group s group = List.iter (declare_or_define_function s) group

  (* let add_combine_prov_constraint s = *)
  (*   let here = Locations.other __LOC__ in *)
  (*   let _, combine_prov_s, combine_prov_def = Builtins.combine_prov_def in *)
  (*   let _, combine_prov_constr_s, _ = Builtins.combine_prov_constr_def in *)
  (*   let[@warning "-8"] [ (provs_s, provs_bt) ] = combine_prov_def.args in *)
  (*   let provs = sym_ (provs_s, provs_bt, here) in *)
  (*   let combined = apply_ combine_prov_s [ provs ] combine_prov_def.return_bt here in *)
  (*   let constr = *)
  (*     translate_term s (apply_ combine_prov_constr_s [ provs; combined ] BT.Bool here) *)
  (*   in *)
  (*   let q = (SMT.atom (CN_Names.fn_name provs_s), translate_base_type provs_bt) in *)
  (*   ack_command s (SMT.assume (SMT.forall [ q ] constr)) *)

  let declare s =
    declare_arith_uf_functions s;
    List.iter (declare_function_group s) (Option.get s.globals.logical_function_order)
  (* add_combine_prov_constraint s *)
end

(** Declare various types always available to the solver. *)
let declare_solver_basics s arities variable_bindings =
  CN_Tuple.declare s arities;
  CN_List.declare s;
  CN_Option.declare s;
  CN_MemByte.declare s;
  CN_Pointer.declare s;
  (* structs may depend only on other structs. datatypes may depend on other datatypes and
     structs. *)
  CN_Structs.declare s;
  CN_Datatypes.declare s;
  List.iter (declare_variable s) variable_bindings;
  CN_Functions.declare s


(* Logging *)

module Logger = struct
  let to_file = ref false

  (** NOTE: this interferes with line numbers *)
  let include_solver_responses = ref false

  let dir = ref (None : string option)

  let log_counter = ref 0 (* Names of SMT files *)

  (** Pick a logger based on the above settings *)
  let make prefix =
    let log_id = !log_counter in
    log_counter := log_id + 1;
    let get_file suf =
      let dir =
        match !dir with
        | Some dir -> dir
        | None ->
          let nm = Printf.sprintf "cn_%.3f" (Unix.gettimeofday ()) in
          let d = Filename.concat (Filename.get_temp_dir_name ()) nm in
          dir := Some d;
          d
      in
      if not (Sys.file_exists dir) then Sys.mkdir dir 0o700 else ();
      open_out (Filename.concat dir (prefix ^ suf ^ string_of_int log_id ^ ".smt"))
    in
    if !to_file then (
      let out = get_file "_send_" in
      if !include_solver_responses then
        { SMT.send = Printf.fprintf out "[->] %s\n%!";
          SMT.receive = Printf.fprintf out "[<-] %s\n%!";
          SMT.stop = (fun _ -> close_out out)
        }
      else
        { SMT.send = Printf.fprintf out "%s\n%!";
          SMT.receive = (fun _ -> ());
          SMT.stop = (fun _ -> close_out out)
        })
    else
      { SMT.send = (fun _ -> ()); SMT.receive = (fun _ -> ()); SMT.stop = (fun _ -> ()) }
end

let solver_path = ref (None : string option)

let solver_type = ref (None : SMT.solver_extensions option)

let solver_flags = ref (None : string list option)

let select_solver_type () =
  let default = SMT.Z3 in
  match !solver_type with
  | Some typ -> typ
  | None ->
    (match !solver_path with
     | None -> default
     | Some path ->
       (match Filename.basename path with
        | "z3" -> SMT.Z3
        | "cvc5" -> SMT.CVC5
        | _ -> default))


let solver_cfg () =
  let base_cfg =
    match select_solver_type () with
    | Z3 -> SMT.z3
    | CVC5 -> SMT.cvc5
    | Other -> failwith "Unsupported solver type."
  in
  { base_cfg with
    exe = Option.value ~default:base_cfg.exe !solver_path;
    opts = Option.value ~default:base_cfg.opts !solver_flags;
    log = Logger.make (SMT.string_of_solver_extension base_cfg.exts)
  }


(** Make a new solver instance *)
let make globals variable_bindings =
  let cfg = solver_cfg () in
  let model_cfg = { cfg with log = Logger.make "model" } in
  let _, ctypes, ctypes_rev, arities =
    let open WellTyped in
    CTS.fold
      (fun ct (i, m, m_rev, arities) ->
         let arities =
           match ct with
           | Sctypes.Void -> arities
           | _ -> IntSet.add (Memory.size_of_ctype ct) arities
         in
         (i + 1, CTypeMap.add ct i m, IntMap.add i ct m_rev, arities))
      (get_cts ())
      (0, CTypeMap.empty, IntMap.empty, CN_Tuple.base_arities)
  in
  let s =
    { smt_solver = SMT.new_solver cfg;
      cur_frame = ref (empty_solver_frame (Some SMT.Sat));
      prev_frames = ref [];
      ctypes;
      ctypes_rev;
      globals;
      model_smt_solver = SMT.new_solver model_cfg
    }
  in
  (* We'd like to use `(reset)` in the model smt solver in-between
     models, but that seems to not work in z3. Instead '(push 1)'
     here, and (pop 1); (push 1) whenever we want to reset. *)
  List.iter (SMT.ack_command s.model_smt_solver) (SMT.incremental cfg);
  SMT.ack_command s.model_smt_solver (SMT.push 1);
  (* regular solver: set incremental and timeout, logging these *)
  List.iter (SMT.ack_command s.smt_solver) (SMT.incremental cfg);
  List.iter (SMT.ack_command s.smt_solver) (SMT.timeout cfg !inc_timeout);
  declare_solver_basics s (IntSet.elements arities) variable_bindings;
  s


(* ---------------------------------------------------------------------------*)
(* Models *)
(* ---------------------------------------------------------------------------*)

type model = Terms.Normal.t -> Terms.Normal.t option

type model_with_q = model * (Sym.t * BaseTypes.t) list

let empty_model = fun it -> Some it

let model_state = ref (None : model_with_q option)

let model () = Option.get !model_state

(** Load a model into the model solver, by running [cmds], followed by
    `check-sat`. *)
let load_model solver cmds =
  let msmt = solver.model_smt_solver in
  SMT.ack_command msmt (SMT.pop 1);
  SMT.ack_command msmt (SMT.push 1);
  List.iter (SMT.ack_command msmt) cmds;
  match SMT.check msmt with SMT.Sat -> () | _ -> failwith "not actually SAT"


(** Models are `MT.t -> MT.t option` [evaluator] functions, each assigned a
    unique ID. An evaluator checks, using the ID, if the model is currently
    loaded; if not it loads the model into the model solver by running the
    [cmds], previously extracted from the regular solver. *)
let record_model =
  let loaded_id = ref (None : int option) in
  fun solver cmds qs ->
    let id = Sym.fresh_int () in
    let evaluator e =
      if not (Option.equal Int.equal !loaded_id (Some id)) then (
        loaded_id := Some id;
        load_model solver cmds);
      let t = translate_term solver e in
      let res = SMT.get_expr solver.model_smt_solver t in
      let res = SMT.no_let res in
      Some (get_ivalue solver.globals solver.ctypes_rev (get_bt e) res)
    in
    model_state := Some (evaluator, qs)


let clear_model () = model_state := None

(* ---------------------------------------------------------------------------*)
(* Try hard *)
(* ---------------------------------------------------------------------------*)

module TryHard = struct
  let translate_forall solver qs body =
    let alpha_rename qs body =
      let comb (s1, bt) (qs1, body1) =
        let s2, body2 = Terms.Normal.alpha_rename s1 body1 in
        ((s2, bt) :: qs1, body2)
      in
      List.fold_right comb qs ([], body)
    in
    let qs, body = alpha_rename qs body in
    let body_ = translate_term solver body in
    let qs_ =
      List.map
        (fun (s, bt) ->
           let name = CN_Names.fn_name s in
           let sort = translate_base_type bt in
           (SMT.atom name, sort))
        qs
    in
    SMT.forall qs_ body_


  let translate_lc solver = function
    | LC.T it -> translate_term solver it
    | LC.Forall ((s, bt), body) -> translate_forall solver [ (s, bt) ] body


  let translate_function solver f args rbt body =
    let loc = Locations.other __LOC__ in
    let arg_exprs = List.map (fun (s, bt) -> MT.sym_ (s, bt, loc)) args in
    translate_forall solver args (eq_ (apply_ f arg_exprs rbt loc, body) loc)


  let translate_functions solver =
    let open Definition.Function in
    List.filter_map
      (fun (f, def) ->
         match def.body with
         | Rec_Def body ->
           (* Normally this would require the relevant functions,
             including `f`, to already have been declared. Here this
             happens lazily (in the `Apply` case), including for `f`. *)
           Some (translate_function solver f def.args def.return_bt body)
         | Def _ -> None
         | Uninterp -> None)
      (Sym.Map.bindings solver.globals.logical_functions)


  let translate_foralls solver assumptions =
    List.map (translate_lc solver) (List.filter LC.is_forall assumptions)
end

let try_hard = ref false

let _unused_try_hard = (TryHard.translate_functions, TryHard.translate_foralls)

(* ---------------------------------------------------------------------------*)
(* Provable *)
(* ---------------------------------------------------------------------------*)

(** Goals are translated to this type *)
type reduction =
  { qs : (Sym.t * BT.t) list; (* quantifier instantiation *)
    expr : Terms.Normal.t; (* translation of goal *)
    extra : Terms.Normal.t list (* additional assumptions *)
  }

(** TODO: maybe we should not have `extra` any more. *)
let reduce_goal assumptions = function
  | LC.T expr -> { expr; qs = []; extra = [] }
  | Forall ((s, bt), expr) ->
    let s, expr = Terms.Normal.alpha_rename s expr in
    let mk_extra = function
      | LC.Forall ((s', bt'), expr') when BT.equal bt bt' ->
        Some Terms.Normal.(subst (make_rename ~from:s' ~to_:s) expr')
      | _ -> None
    in
    let extra = List.filter_map mk_extra (LC.Set.elements assumptions) in
    { expr; qs = [ (s, bt) ]; extra }


(** Add an assertion (assumed to have already been simplified).
    Quantified assertions are ignored. *)
let assume solver = function
  | LC.Forall _ -> ()
  | LC.T (IT (Const (Bool true), _, _)) -> ()
  | LC.T it ->
    let cf = !(solver.cur_frame) in
    ack_command solver (SMT.assume (translate_term solver it));
    clear_model ();
    let new_consistency =
      match cf.consistency with
      | _ when is_false it -> Some SMT.Unsat
      | Some Unsat -> Some Unsat
      | Some (Sat | Unknown) -> None
      | None -> None
    in
    set_consistency new_consistency cf


let check_new_solver cfg cmds =
  let s = SMT.new_solver cfg in
  List.iter (SMT.ack_command s) cmds;
  let result = SMT.check s in
  s.stop ();
  result


let reset_solver_and_check s cmds =
  let cfg = solver_cfg () in
  s.smt_solver.stop ();
  s.smt_solver <- SMT.new_solver cfg;
  List.iter (SMT.ack_command s.smt_solver) (SMT.incremental cfg);
  List.iter (debug_ack_command s) (get_commands_with_pushes s);
  let result = if !hybrid then check_new_solver cfg cmds else SMT.check s.smt_solver in
  List.iter (SMT.ack_command s.smt_solver) (SMT.timeout cfg !inc_timeout);
  result


let provable_or_unknown ~loc ~solver ~assumptions ~simp_ctxt lc =
  clear_model ();
  let lc = Simplify.LogicalConstraints.simp simp_ctxt lc in
  let cf = !(solver.cur_frame) in
  match (lc, cf.consistency) with
  | LC.T (IT (Const (Bool true), _, _)), _ ->
    `True (* shortcut, as similarly suggested by Robbert *)
  | LC.T (IT (Const (Bool false), _, _)), Some Sat ->
    record_model solver (get_commands solver) [];
    `False
  | _, Some Unsat -> `True
  | _ ->
    let { qs; expr; extra } = reduce_goal assumptions lc in
    push solver;
    List.iter (declare_variable solver) qs;
    List.iter (fun t -> assume solver (T t)) (not_ expr loc :: extra);
    let cmds = get_commands solver in
    let answer =
      match !inc_enabled with
      | false -> check_new_solver solver.smt_solver.config cmds
      | true ->
        (match SMT.check solver.smt_solver with
         | Unknown -> reset_solver_and_check solver cmds
         | answer -> answer)
    in
    pop solver 1;
    (match answer with
     | Unsat ->
       if LC.is_false lc && List.is_empty extra then
         set_consistency (Some Unsat) !(solver.cur_frame);
       `True
     | Sat ->
       set_consistency (Some Sat) !(solver.cur_frame);
       List.iter (set_consistency (Some Sat)) !(solver.prev_frames);
       record_model solver cmds qs;
       `False
     | Unknown ->
       record_model solver cmds qs;
       `Unknown)


(** The main way to query the solver. *)
let provable ~loc ~solver ~assumptions ~simp_ctxt ?(purpose = "") lc =
  let start_time = Pp.time_start () in
  let result =
    match provable_or_unknown ~loc ~solver ~assumptions ~simp_ctxt lc with
    | `True -> `True
    | `False -> `False
    | `Unknown -> `False
  in
  Pp.time_end "SOLVER QUERY" ~info1:purpose ~info2:(lazy (LC.pp lc)) start_time;
  result


let eval mo t = mo t
