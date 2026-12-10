open Utils
module CF = Cerb_frontend
module A = CF.AilSyntax
module C = CF.Ctype

type ail_bindings_and_statements =
  A.bindings * CF.GenTypes.genTypeCategory A.statement_ list

(* Differentiate between whether return statement carries an expression or not *)
type return_kind =
  | ReturnVoid
  | ReturnExpr of CF.GenTypes.genTypeCategory A.expression

(* Injections are treated differently depending on whether they involve returns or not *)
type injection_kind =
  | ReturnInj of return_kind
  | NonReturnInj

type ownership_injection =
  { loc : Cerb_location.t;
    bs_and_ss : ail_bindings_and_statements;
    injection_kind : injection_kind
  }

let get_cn_stack_depth_sym = Sym.fresh "get_cn_stack_depth"

let cn_stack_depth_incr_sym = Sym.fresh "ghost_stack_depth_incr"

let cn_stack_depth_decr_sym = Sym.fresh "ghost_stack_depth_decr"

let cn_postcondition_leak_check_sym = Sym.fresh "cn_postcondition_leak_check"

let cn_loop_put_back_ownership_sym = Sym.fresh "cn_loop_put_back_ownership"

let cn_loop_leak_check_sym = Sym.fresh "cn_loop_leak_check"

let c_add_ownership_fn_sym = Sym.fresh "c_add_to_ghost_state"

let c_remove_ownership_fn_sym = Sym.fresh "c_remove_from_ghost_state"

(* TODO: Use these to reduce verbosity of output. Mirrors C+CN input slightly less since
   we replace declarations with a call to one of these macros
   let c_declare_and_map_local_sym = Sym.fresh "c_declare_and_map_local"

   let c_declare_init_and_map_local_sym = Sym.fresh "c_declare_init_and_map_local"
*)

(* <sym>_addr_cn, its binding, and convert_to_cn_pointer(&<sym>) *)
let generate_c_local_cn_addr sym =
  (* Hardcoding parts of cn_to_ail_base_type to prevent circular dependency between
      this module and Cn_internal_to_ail, which includes Ownership already. *)
  let cn_addr_sym = generate_sym_with_suffix ~suffix:"_addr_cn" sym in
  let annots = [ CF.Annot.Atypedef (Sym.fresh "cn_pointer") ] in
  (* Ctype_ doesn't matter to pretty-printer when typedef annotations are present *)
  let cn_ptr_ctype = mk_ctype ~annots C.Void in
  let binding = create_binding cn_addr_sym cn_ptr_ctype in
  let addr_of_sym = mk_expr A.(AilEunary (Address, mk_expr (AilEident sym))) in
  let fcall_sym = Sym.fresh "convert_to_cn_pointer" in
  let conversion_fcall = A.(AilEcall (mk_expr (AilEident fcall_sym), [ addr_of_sym ])) in
  (cn_addr_sym, binding, mk_expr conversion_fcall)


let generate_c_local_cn_addr_var sym =
  let cn_addr_sym, binding, conversion_fcall = generate_c_local_cn_addr sym in
  let decl = A.(AilSdeclaration [ (cn_addr_sym, Some conversion_fcall) ]) in
  (binding, decl)


(* c_map_local_to_stack_depth(&xs, sizeof(struct node * )) *)

let generate_c_local_ownership_entry_fcall (local_sym, local_ctype) =
  let local_ident = mk_expr A.(AilEident local_sym) in
  let arg1 = A.(AilEunary (Address, local_ident)) in
  let arg2 = A.(AilEsizeof (C.no_qualifiers, local_ctype)) in
  let arg3 = A.(AilEcall (mk_expr (AilEident get_cn_stack_depth_sym), [])) in
  mk_expr
    (AilEcall
       (mk_expr (AilEident c_add_ownership_fn_sym), List.map mk_expr [ arg1; arg2; arg3 ]))


let generate_c_local_ownership_entry ~is_register sym_ctype_pair =
  if not is_register then
    Some A.(AilSexpr (generate_c_local_ownership_entry_fcall sym_ctype_pair))
  else
    None


let generate_c_local_ownership_entry_bs_and_ss
      ~contains_user_spec
      ~is_register
      (sym, ctype)
  =
  (* Don't instrument register variables -- taking their address is forbidden *)
  if is_register then
    ([], [])
  else (
    let entry_fcall_stat =
      Option.get (generate_c_local_ownership_entry ~is_register:false (sym, ctype))
    in
    if contains_user_spec then (
      let addr_cn_binding, addr_cn_decl = generate_c_local_cn_addr_var sym in
      ([ addr_cn_binding ], [ entry_fcall_stat; addr_cn_decl ]))
    else
      ([], [ entry_fcall_stat ]))


let generate_c_local_cn_addr_bs_ss ~contains_user_spec ~is_register sym =
  (* Don't instrument register variables -- taking their address is forbidden *)
  if contains_user_spec && not is_register then (
    let addr_cn_binding, addr_cn_decl = generate_c_local_cn_addr_var sym in
    ([ addr_cn_binding ], [ addr_cn_decl ]))
  else
    ([], [])


type entry_register_inj =
  { initialiser_loc : Cerb_location.t;
    entry_register_fcalls : CF.GenTypes.genTypeCategory A.expression list;
    cast_ctype : C.ctype option
  }

type c_local_entry_injs =
  { entry_register_injs : entry_register_inj list;
    post_decl_injs :
      (Cerb_location.t * A.bindings * CF.GenTypes.genTypeCategory A.statement_ list) list
      (* Registration of locals not registered within an initialiser + <sym>_addr_cn declarations *)
  }

(* cn_for_loop_<fresh> = &xs *)
let generate_c_for_loop_addr_assign (for_loop_addr_sym, local_sym) =
  let local_addr = mk_expr A.(AilEunary (Address, mk_expr (AilEident local_sym))) in
  mk_expr A.(AilEassign (mk_expr (AilEident for_loop_addr_sym), local_addr))


(* <sym>_addr_cn = convert_to_cn_pointer(&<sym>) *)
let generate_c_for_loop_cn_addr_assign sym =
  let cn_addr_sym, _, conversion_fcall = generate_c_local_cn_addr sym in
  mk_expr A.(AilEassign (mk_expr (AilEident cn_addr_sym), conversion_fcall))


let generate_c_local_ownership_entry_inj
      ~contains_user_spec
      ~for_loop_addr_syms
      loc
      decls
      bindings
  =
  (* Unregistered locals are registered in the next initialiser *)
  let entry_register_injs, unregistered =
    List.fold_left
      (fun (injs, unregistered) (sym, e_opt) ->
         let _, ((_, _, is_register), _, _, ctype) = find_binding bindings sym in
         if is_register then
           (injs, unregistered)
         else (
           let unregistered = unregistered @ [ (sym, ctype) ] in
           match e_opt with
           (* These stay in unregistered, as they cannot be wrapped in a comma expression:
                - an initialiser list, e.g. struct s x = { 1, 2 }, which also has no location
                - a string literal initialising an array, e.g. char s[] = "abc" *)
           | Some
               (A.AnnotatedExpression (_, _, _, (AilEstruct _ | AilEarray _ | AilEunion _)))
           | None ->
             (injs, unregistered)
           | Some (A.AnnotatedExpression (_, _, e_loc, _) as e) ->
             let entry_register_fcalls =
               List.concat_map
                 (fun (sym, ctype) ->
                    let entry_fcall =
                      generate_c_local_ownership_entry_fcall (sym, ctype)
                    in
                    match List.assoc_opt Sym.equal sym for_loop_addr_syms with
                    | Some for_loop_addr_sym ->
                      let addr_assign =
                        generate_c_for_loop_addr_assign (for_loop_addr_sym, sym)
                      in
                      if contains_user_spec then
                        [ entry_fcall;
                          addr_assign;
                          generate_c_for_loop_cn_addr_assign sym
                        ]
                      else
                        [ entry_fcall; addr_assign ]
                    | None -> [ entry_fcall ])
                 unregistered
             in
             (* A constant is not a null pointer constant inside a comma expression, so the constant initialiser needs to be explicitly cast to the pointer type *)
             let cast_ctype =
               match rm_ctype ctype with
               | C.Pointer _ when CF.AilSyntaxAux.is_null_pointer_constant e -> Some ctype
               | _ -> None
             in
             ( injs @ [ { initialiser_loc = e_loc; entry_register_fcalls; cast_ctype } ],
               [] )))
      ([], [])
      decls
  in
  (* if any unregistered vars remaining, register them after the declaration *)
  let post_decl_entry_register_stats =
    List.filter_map (generate_c_local_ownership_entry ~is_register:false) unregistered
  in
  let addr_cn_bs_and_ss =
    List.map
      (fun (sym, _) ->
         let _, ((_, _, is_register), _, _, _) = find_binding bindings sym in
         generate_c_local_cn_addr_bs_ss ~contains_user_spec ~is_register sym)
      decls
  in
  let addr_cn_bs, addr_cn_ss = List.split addr_cn_bs_and_ss in
  let post_decl_injs =
    [ ( get_end_loc loc,
        List.concat addr_cn_bs,
        post_decl_entry_register_stats @ List.concat addr_cn_ss )
    ]
  in
  { entry_register_injs; post_decl_injs }


(* void* cn_for_loop_<fresh> = 0; *)
let generate_c_for_loop_addr_decl for_loop_addr_sym =
  (* Mark as const volatile *)
  let qs = C.{ const = true; restrict = false; volatile = true } in
  let ctype = mk_ctype C.(Pointer (qs, mk_ctype Void)) in
  let binding = create_binding for_loop_addr_sym ctype in
  (* Initialise to 0, in case never initialised in header, for unmapping from ghost state later. Unmapping 0 is harmless *)
  let zero =
    mk_expr A.(AilEconst (ConstantInteger (IConstant (Z.zero, Decimal, None))))
  in
  (binding, A.(AilSdeclaration [ (for_loop_addr_sym, Some zero) ]))


(* c_remove_from_ghost_state(<addr>, sizeof(struct node * )); *)
let generate_c_ownership_exit addr ctype =
  let arg2 = A.(AilEsizeof (C.no_qualifiers, ctype)) in
  A.(
    AilSexpr
      (mk_expr
         (AilEcall
            ( mk_expr (AilEident c_remove_ownership_fn_sym),
              List.map mk_expr [ addr; arg2 ] ))))


(* c_remove_local_footprint(&xs, cn_ownership_global_ghost_state,
   sizeof(struct node * )); *)
let generate_c_local_ownership_exit ~is_register (local_sym, local_ctype) =
  if not is_register then (
    let local_ident = mk_expr A.(AilEident local_sym) in
    Some (generate_c_ownership_exit A.(AilEunary (Address, local_ident)) local_ctype))
  else
    None


let get_c_local_ownership_checking ~contains_user_spec params =
  let entry_ownership_bs_and_ss =
    List.map
      (fun (sym, (_, ctype, is_register)) ->
         generate_c_local_ownership_entry_bs_and_ss
           ~contains_user_spec
           ~is_register
           (sym, ctype))
      params
  in
  let entry_ownership_bs, entry_ownership_ss = List.split entry_ownership_bs_and_ss in
  let exit_ownership_stats =
    List.filter_map
      (fun (sym, (_, ctype, is_register)) ->
         generate_c_local_ownership_exit ~is_register (sym, ctype))
      params
  in
  ( (List.concat entry_ownership_bs, List.concat entry_ownership_ss),
    ([], exit_ownership_stats) )


let rec collect_visibles bindings = function
  | [] -> []
  | A.{ loc = _; desug_info = _; attrs = _; node = AilSdeclaration decls } :: ss ->
    let decl_syms_and_ctypes =
      List.filter_map
        (fun (sym, _) ->
           let _, ((_, _, is_register), _, _, ctype) = find_binding bindings sym in
           if not is_register then
             Some (sym, ctype)
           else
             None)
        decls
    in
    decl_syms_and_ctypes @ collect_visibles bindings ss
  | _ :: ss -> collect_visibles bindings ss


let rec take n = function
  | [] -> []
  | x :: xs ->
    if n = 0 then
      []
    else
      x :: take (n - 1) xs


let rec get_c_control_flow_ownership_injs_aux
          break_vars
          continue_vars
          in_scope_vars
          bindings
          A.{ loc; desug_info; attrs = _; node = s_ }
  : ownership_injection list
  =
  match s_ with
  | A.(AilSdeclaration _) -> []
  | AilSblock (bs, ss) ->
    let injs =
      List.mapi
        (fun i s ->
           let ss_ = take (i + 1) ss in
           (* Take care of register variables here so `is_register` is always set to false at injection points *)
           let visibles = collect_visibles (bs @ bindings) ss_ in
           get_c_control_flow_ownership_injs_aux
             (visibles @ break_vars)
             (visibles @ continue_vars)
             (visibles @ in_scope_vars)
             (bs @ bindings)
             s)
        ss
    in
    List.concat injs
  | AilSif (_, s1, s2) ->
    let injs =
      get_c_control_flow_ownership_injs_aux
        break_vars
        continue_vars
        in_scope_vars
        bindings
        s1
    in
    let injs' =
      get_c_control_flow_ownership_injs_aux
        break_vars
        continue_vars
        in_scope_vars
        bindings
        s2
    in
    injs @ injs'
  | AilSwhile (_, s, _) | AilSdo (s, _, _) ->
    get_c_control_flow_ownership_injs_aux
      []
      []
      in_scope_vars
      bindings
      s (* For while and do-while loops *)
  | AilSswitch (_, s) ->
    get_c_control_flow_ownership_injs_aux [] continue_vars in_scope_vars bindings s
  | AilSlabel (label_sym, s, label_annot_opt) ->
    let inj =
      (* Check that label is an actual label from the source, and not one introduced in the Cerberus pipeline.
      See here: https://github.com/rems-project/cerberus/blob/master/frontend/model/cabs_to_ail.lem#L3715
      and here: https://github.com/rems-project/cerberus/blob/master/frontend/model/translation.lem#L3896
      *)
      match label_annot_opt with
      | None ->
        let offset = String.length (Sym.pp_string label_sym) + 1 in
        let loc_after_label = get_start_loc ~offset loc in
        [ { loc = loc_after_label;
            bs_and_ss =
              ( [],
                List.filter_map
                  (generate_c_local_ownership_entry ~is_register:false)
                  in_scope_vars );
            injection_kind = NonReturnInj
          }
        ]
      | _ -> []
    in
    let injs =
      get_c_control_flow_ownership_injs_aux
        break_vars
        continue_vars
        in_scope_vars
        bindings
        s
    in
    inj @ injs
  | AilScase (_, s) | AilScase_rangeGNU (_, _, s) | AilSdefault s ->
    get_c_control_flow_ownership_injs_aux
      break_vars
      continue_vars
      in_scope_vars
      bindings
      s
  | AilSgoto _ ->
    (match desug_info.desug_case with
     | Some Desug_continue ->
       let loc_before_continue = get_start_loc loc in
       [ { loc = loc_before_continue;
           bs_and_ss =
             ( [],
               List.filter_map
                 (generate_c_local_ownership_exit ~is_register:false)
                 continue_vars );
           injection_kind = NonReturnInj
         }
       ]
     | _ ->
       (* In this case, we are dealing with a for-real C goto *)
       (* Unmap addresses of all in-scope variables *)
       let loc_before_goto = get_start_loc loc in
       [ { loc = loc_before_goto;
           bs_and_ss =
             ( [],
               List.filter_map
                 (generate_c_local_ownership_exit ~is_register:false)
                 in_scope_vars );
           injection_kind = NonReturnInj
         }
       ])
  | AilSreturnVoid ->
    [ { loc;
        bs_and_ss =
          ( [],
            List.filter_map
              (generate_c_local_ownership_exit ~is_register:false)
              in_scope_vars );
        injection_kind = ReturnInj ReturnVoid
      }
    ]
  | AilSreturn e ->
    [ { loc;
        bs_and_ss =
          ( [],
            List.filter_map
              (generate_c_local_ownership_exit ~is_register:false)
              in_scope_vars );
        injection_kind = ReturnInj (ReturnExpr e)
      }
    ]
  | AilSbreak ->
    let loc_before_break = get_start_loc loc in
    [ { loc = loc_before_break;
        bs_and_ss =
          ( [],
            List.filter_map
              (generate_c_local_ownership_exit ~is_register:false)
              break_vars );
        injection_kind = NonReturnInj
      }
    ]
  (* Continue dealt with in AilSgoto case *)
  | AilScontinue | AilSskip | AilSexpr _ | AilSpar _ | AilSreg_store _ | AilSmarker _
  | AilSasm _ ->
    []


let get_c_control_flow_ownership_injs stat =
  get_c_control_flow_ownership_injs_aux [] [] [] [] stat


(* Injections for a for loop that declares variable(s) *)
type for_loop_inj_info =
  { loc : Cerb_location.t;
    entry_register_injs : entry_register_inj list;
    entry_bs_and_ss : ail_bindings_and_statements;
    exit_ss : CF.GenTypes.genTypeCategory A.statement_ list
  }

type block_local_injs =
  { standard_injs : ownership_injection list;
    gcc_stat_as_expr_injs : (Cerb_location.t * (C.ctype * Sym.t)) list;
    (* One special injection needed for GCC-stats-as-exprs -- create ghost variable for 'returning' value of stat-expr *)
    local_entry_injs : entry_register_inj list;
    for_loop_injs : for_loop_inj_info list
  }

let empty_block_local_injs =
  { standard_injs = [];
    gcc_stat_as_expr_injs = [];
    local_entry_injs = [];
    for_loop_injs = []
  }


(* Most common case - no injections for GCC stats-as-exprs *)
let ret_standard_injs injs =
  let standard_injs =
    List.map
      (fun (loc, bs, ss) -> { loc; bs_and_ss = (bs, ss); injection_kind = NonReturnInj })
      injs
  in
  { empty_block_local_injs with standard_injs }


let ret_gcc_injs injs = { empty_block_local_injs with gcc_stat_as_expr_injs = injs }

let ret_local_entry_injs injs = { empty_block_local_injs with local_entry_injs = injs }

let ret_for_loop_injs injs = { empty_block_local_injs with for_loop_injs = injs }

let concat_block_local_injs injs =
  { standard_injs = List.concat_map (fun injs -> injs.standard_injs) injs;
    gcc_stat_as_expr_injs = List.concat_map (fun injs -> injs.gcc_stat_as_expr_injs) injs;
    local_entry_injs = List.concat_map (fun injs -> injs.local_entry_injs) injs;
    for_loop_injs = List.concat_map (fun injs -> injs.for_loop_injs) injs
  }


(* Ghost state tracking for stack-allocated variables in blocks *)
let get_c_block_entry_exit_injs_aux ~contains_user_spec cerb_conf bindings s =
  let get_exit_injs ?(offset = 0) loc bs =
    let exit_injs =
      List.filter_map
        (fun (b_sym, ((_, _, is_register), _, _, b_ctype)) ->
           if not is_register then
             Some
               ( get_end_loc ~offset loc,
                 Option.get
                   (generate_c_local_ownership_exit ~is_register:false (b_sym, b_ctype))
               )
           else
             None)
        bs
    in
    List.map (fun (loc, stat) -> (loc, [], [ stat ])) exit_injs
  in
  let gen_standard_block_injs (bs, ss) f_stmt_injs loc =
    let exit_injs = get_exit_injs ~offset:(-1) loc bs in
    let exit_injs' = ret_standard_injs exit_injs in
    let stat_injs = List.map (fun s -> f_stmt_injs bs s) ss in
    concat_block_local_injs [ concat_block_local_injs stat_injs; exit_injs' ]
  in
  let rec aux_expr (A.AnnotatedExpression (gtc, _, _, e_)) =
    match e_ with
    | AilEgcc_statement (bs, ss) ->
      (* implicit check that ss is non-empty *)
      (match List.last ss with
       | Some A.{ loc = loc'; desug_info = _; attrs = _; node = _ } ->
         let injs = concat_block_local_injs (List.map (aux_stmt bs) ss) in
         let exit_injs = ret_standard_injs (get_exit_injs loc' bs) in
         let ret_injs =
           match gtc with
           | CF.GenTypes.GenLValueType (_, C.Ctype (_, C.Void), _) | GenRValueType GenVoid
             ->
             empty_block_local_injs
           | _ ->
             let gcc_cn_ret_sym =
               Sym.fresh ("__cn_gcc_" ^ Pp.plain (Sym.pp (Sym.fresh_anon ())))
             in
             let ctype =
               (* Based on CF.Translation_aux.qualified_ctype_of *)
               match
                 CF.ErrorMonad.runErrorMonad
                   cerb_conf
                   (Cimpl.get ())
                   (CF.GenTypesAux.interpret_genTypeCategory
                      Cerb_location.unknown
                      (Cimpl.get_int ())
                      gtc)
               with
               | Right (CF.GenTypes.LValueType (_, ty, _)) | Right (RValueType ty) -> ty
               | Left
                   ( _,
                     CF.TypingError.TError_MiscError
                       (CF.TypingError.UntypableIntegerConstant _) ) ->
                 failwith "untypeable integer constant"
               | _ -> failwith "impossible case"
             in
             let ret_inj_1 =
               ret_gcc_injs [ (get_start_loc loc', (ctype, gcc_cn_ret_sym)) ]
             in
             let ret_inj_2 =
               ret_standard_injs
                 [ ( get_end_loc loc',
                     [],
                     [ A.(AilSexpr (mk_expr (AilEident gcc_cn_ret_sym))) ] )
                 ]
             in
             concat_block_local_injs [ ret_inj_1; ret_inj_2 ]
         in
         concat_block_local_injs [ injs; exit_injs; ret_injs ]
       | None -> empty_block_local_injs)
    | AilEunion (_, _, None)
    | AilEoffsetof _ | AilEbuiltin _ | AilEstr _ | AilEconst _ | AilEident _
    | AilEsizeof _ | AilEalignof _ | AilEreg_load _ | AilEinvalid _
    | AilElabel_addressGNU _ ->
      empty_block_local_injs
    | AilEsizeof_expr e
    | AilErvalue e
    | AilEunary (_, e)
    | AilEcast (_, _, e)
    | AilEassert e
    | AilEunion (_, _, Some e)
    | AilEcompound (_, _, e)
    | AilEmemberof (e, _)
    | AilEmemberofptr (e, _)
    | AilEannot (_, e)
    | AilEva_start (e, _)
    | AilEva_arg (e, _)
    | AilEva_end e
    | AilEprint_type e
    | AilEbmc_assume e
    | AilEarray_decay e
    | AilEfunction_decay e
    | AilEatomic e ->
      aux_expr e
    | AilEbinary (e1, _, e2)
    | AilEcond (e1, None, e2)
    | AilEva_copy (e1, e2)
    | AilEassign (e1, e2)
    | AilEcompoundAssign (e1, _, e2) ->
      let injs = aux_expr e1 in
      let injs' = aux_expr e2 in
      concat_block_local_injs [ injs; injs' ]
    | AilEcond (e1, Some e2, e3) ->
      let injs = aux_expr e1 in
      let injs' = aux_expr e2 in
      let injs'' = aux_expr e3 in
      concat_block_local_injs [ injs; injs'; injs'' ]
    | AilEcall (e, es) ->
      let injs = aux_expr e in
      let injs' = List.map aux_expr es in
      concat_block_local_injs [ injs; concat_block_local_injs injs' ]
    | AilEgeneric (e, _, gas) ->
      let injs = aux_expr e in
      let injs' =
        List.map (function A.AilGAtype (_, _, e) | AilGAdefault e -> aux_expr e) gas
      in
      concat_block_local_injs [ injs; concat_block_local_injs injs' ]
    | AilEarray (_, _, xs) ->
      concat_block_local_injs
        (List.map (function None -> empty_block_local_injs | Some e -> aux_expr e) xs)
    | AilEstruct (_, xs) ->
      concat_block_local_injs
        (List.map
           (function _, None -> empty_block_local_injs | _, Some e -> aux_expr e)
           xs)
  and aux_stmt bindings A.{ loc; desug_info; node = s_; _ } : block_local_injs =
    let is_forloop =
      match desug_info.desug_case with Some Desug_forloop -> true | _ -> false
    in
    match s_ with
    | A.(AilSdeclaration decls) ->
      let entry_injs =
        generate_c_local_ownership_entry_inj
          ~contains_user_spec
          ~for_loop_addr_syms:[]
          loc
          decls
          bindings
      in
      let injs' =
        List.map
          (fun (_, e_opt) ->
             match e_opt with Some e -> aux_expr e | None -> empty_block_local_injs)
          decls
      in
      concat_block_local_injs
        [ ret_standard_injs entry_injs.post_decl_injs;
          ret_local_entry_injs entry_injs.entry_register_injs;
          concat_block_local_injs injs'
        ]
    | AilSblock
        ( bs,
          ([ A.{ loc = decl_loc; node = AilSdeclaration decls; _ };
             A.{ node = A.AilSwhile (_, s, _); _ }
           ] as ss) ) ->
      if is_forloop then (
        (* A for loop's variables are out of scope after the loop, so are unregistered via pointers *)
        let for_loop_vars =
          List.filter_map
            (fun (sym, _) ->
               let _, ((_, _, is_register), _, _, ctype) = find_binding bs sym in
               if is_register then None else Some (sym, ctype))
            decls
        in
        let for_loop_addr_syms =
          List.map
            (fun (sym, _) ->
               (sym, Sym.fresh ("cn_for_loop_" ^ Pp.plain (Sym.pp (Sym.fresh_anon ())))))
            for_loop_vars
        in
        let entry_injs =
          generate_c_local_ownership_entry_inj
            ~contains_user_spec
            ~for_loop_addr_syms
            decl_loc
            decls
            bs
        in
        (* <sym>_addr_cn is declared before the loop too, and set inside the initialiser *)
        let cn_addr_bs_and_decls =
          if contains_user_spec then
            List.map
              (fun (sym, _) ->
                 let cn_addr_sym, binding, _ = generate_c_local_cn_addr sym in
                 (binding, A.(AilSdeclaration [ (cn_addr_sym, None) ])))
              for_loop_vars
          else
            []
        in
        let for_loop_addr_bs, for_loop_addr_decls =
          List.split
            (List.map
               (fun (_, addr_sym) -> generate_c_for_loop_addr_decl addr_sym)
               for_loop_addr_syms
             @ cn_addr_bs_and_decls)
        in
        let for_loop_exit_stats =
          List.map2
            (fun (_, ctype) (_, addr_sym) ->
               generate_c_ownership_exit (A.AilEident addr_sym) ctype)
            for_loop_vars
            for_loop_addr_syms
        in
        let for_loop_inj_info =
          { loc;
            entry_register_injs = entry_injs.entry_register_injs;
            entry_bs_and_ss = (for_loop_addr_bs, for_loop_addr_decls);
            exit_ss = for_loop_exit_stats
          }
        in
        let injs' = aux_stmt [] s in
        (* TODO: Register variables that couldn't be registered yet (e.g. list initialisers, uninitialised declared vars). Currently thrown away by not returning entry_injs.post_decl_injs *)
        concat_block_local_injs [ ret_for_loop_injs [ for_loop_inj_info ]; injs' ])
      else
        gen_standard_block_injs (bs, ss) aux_stmt loc
    | AilSblock (bs, ss) -> gen_standard_block_injs (bs, ss) aux_stmt loc
    | AilSif (e, s1, s2) ->
      let injs = aux_expr e in
      let injs' = aux_stmt bindings s1 in
      let injs'' = aux_stmt bindings s2 in
      concat_block_local_injs [ injs; injs'; injs'' ]
    | AilSwhile (e, s, _) | AilSdo (s, e, _) | AilSswitch (e, s) ->
      let injs = aux_expr e in
      let injs' = aux_stmt bindings s in
      concat_block_local_injs [ injs; injs' ]
    | AilScase (_, s) | AilScase_rangeGNU (_, _, s) | AilSdefault s | AilSlabel (_, s, _)
      ->
      aux_stmt bindings s
    | AilSreturn e | AilSexpr e | AilSreg_store (_, e) -> aux_expr e
    | AilSgoto _ | AilScontinue | AilSbreak | AilSskip | AilSreturnVoid | AilSpar _
    | AilSmarker _ | AilSasm _ ->
      empty_block_local_injs
  in
  aux_stmt bindings s


let get_c_block_entry_exit_injs ~contains_user_spec cerb_conf stat =
  get_c_block_entry_exit_injs_aux ~contains_user_spec cerb_conf [] stat


let rec remove_duplicates ds = function
  | [] -> []
  | l :: ls ->
    let loc_eq_fn loc loc' =
      String.equal
        (Cerb_location.location_to_string loc)
        (Cerb_location.location_to_string loc')
    in
    if List.mem loc_eq_fn l ds then
      remove_duplicates ds ls
    else
      l :: remove_duplicates (l :: ds) ls


let get_c_block_local_ownership_checking_injs ~contains_user_spec cerb_conf statement =
  let block_local_injs =
    get_c_block_entry_exit_injs ~contains_user_spec cerb_conf statement
  in
  let injs' = get_c_control_flow_ownership_injs statement in
  let injs = block_local_injs.standard_injs @ injs' in
  let locs = List.map (fun (o_inj : ownership_injection) -> o_inj.loc) injs in
  let locs = remove_duplicates [] locs in
  let rec combine_injs_over_location loc = function
    | [] -> []
    | (inj : ownership_injection) :: injs' ->
      if
        String.equal
          (Cerb_location.location_to_string loc)
          (Cerb_location.location_to_string inj.loc)
      then (
        let bs, ss = inj.bs_and_ss in
        (bs, ss, inj.injection_kind) :: combine_injs_over_location loc injs')
      else
        combine_injs_over_location loc injs'
  in
  (* If any of the individual injections to be combined is a return injection, the entire combined injection becomes a return injection *)
  let rec get_return_inj_kind = function
    | [] -> NonReturnInj
    | ReturnInj r :: _ -> ReturnInj r
    | NonReturnInj :: xs -> get_return_inj_kind xs
  in
  (* Injections at the same location need to be grouped together *)
  let combined_injs =
    List.map
      (fun l ->
         let injs' = combine_injs_over_location l injs in
         let bs_list, ss_list, inj_kind_list = Utils.list_split_three injs' in
         let inj_kind = get_return_inj_kind inj_kind_list in
         { loc = l;
           bs_and_ss = (List.concat bs_list, List.concat ss_list);
           injection_kind = inj_kind
         })
      locs
  in
  { block_local_injs with standard_injs = combined_injs }


let get_c_fn_local_ownership_checking_injs
      ~contains_user_spec
      cerb_conf
      sym
      (sigm : CF.GenTypes.genTypeCategory CF.AilSyntax.sigma)
  =
  match
    ( List.assoc_opt Sym.equal sym sigm.function_definitions,
      List.assoc_opt Sym.equal sym sigm.declarations )
  with
  | ( Some (_, _, _, param_syms, fn_body),
      Some (_, _, Decl_function (_, _, param_types, _, _, _)) ) ->
    (* let param_types = List.map (fun (_, ctype, _) -> ctype) param_types in *)
    let params = List.combine param_syms param_types in
    let ownership_stats_pair =
      get_c_local_ownership_checking ~contains_user_spec params
    in
    let block_injs =
      get_c_block_local_ownership_checking_injs ~contains_user_spec cerb_conf fn_body
    in
    (Some ownership_stats_pair, block_injs)
  | _, _ -> (None, empty_block_local_injs)
