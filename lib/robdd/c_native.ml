type t
external constant : int -> bool -> t = "caml_robdd_constant"
external node : int -> int -> t -> t -> t = "caml_robdd_node"
external top : t -> int = "caml_robdd_top"
external truth : t -> bool = "caml_robdd_truth"
external children : t -> t * t = "caml_robdd_children"
external live_handles : unit -> int = "caml_robdd_live_handles"
external not_ : t -> t = "caml_robdd_not"
external boolean : int -> t -> t -> t = "caml_robdd_boolean"
let and_ a b = boolean 0 a b
let or_ a b = boolean 1 a b
external node_calls : unit -> int = "caml_robdd_node_calls"
