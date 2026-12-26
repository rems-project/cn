module AT = ArgumentTypes

type t = unit AT.t

let i_pp = fun () -> Pp.(!^"I")

let pp = AT.pp i_pp

let i_subst _subst () = ()

let subst = AT.subst i_subst

let alpha_rename = AT.alpha_rename i_subst

let alpha_rename_ = AT.alpha_rename_ i_subst

let free_vars = AT.free_vars (fun () -> Sym.Set.empty)

let mComputational (bound, oinfo) t = AT.Computational (bound, oinfo, t)

let get_computational_bt = function
  | AT.Computational ((_s, bt), _info, _rt) -> bt
  | _ -> assert false


let dtree = AT.dtree (fun () -> Dleaf Pp.(!^"()"))
