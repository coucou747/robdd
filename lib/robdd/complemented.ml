module Make (Var : Intf.Variable) : Intf.S with type var = Var.t =
  Complemented_core.Make (Var)
