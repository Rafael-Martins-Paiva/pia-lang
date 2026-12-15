val prune : Check_types.ty -> Check_types.ty
val occurs : Check_types.tyvar -> Check_types.ty -> bool
val unify : Check_types.ty -> Check_types.ty -> unit
val type_mismatch : Check_types.ty -> Check_types.ty -> unit
val type_name : Check_types.ty -> string
