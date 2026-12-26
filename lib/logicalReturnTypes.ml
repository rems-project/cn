module LAT = LogicalArgumentTypes

type t = unit LAT.t

let i_subst _subst () = ()

let subst = LAT.subst i_subst

let suitably_alpha_rename = LAT.suitably_alpha_rename i_subst

let alpha_rename = LAT.alpha_rename i_subst

let alpha_rename_ = LAT.alpha_rename_ i_subst

let i_pp = fun () -> Pp.(!^"I")

let pp_aux = LAT.pp_aux i_pp

let pp = LAT.pp (fun () -> Pp.(!^"I"))

let free_vars = LAT.free_vars (fun () -> Sym.Set.empty)

let dtree = LAT.dtree (fun () -> Dleaf Pp.(!^"I"))

let mDefine (name, bound, info) t = LAT.Define ((name, bound), info, t)

let mResource (bound, info) t = LAT.Resource (bound, info, t)

let mConstraint (bound, info) t = LAT.Constraint (bound, info, t)

let mDefines ds = List.fold_right mDefine ds

let mResources rs = List.fold_right mResource rs

let mConstraints cs = List.fold_right mConstraint cs
