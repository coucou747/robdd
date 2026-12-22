exception Deadline_exceeded
let () = Callback.register_exception "robdd.deadline_exceeded" Deadline_exceeded
external deadline_begin : float -> unit = "caml_robdd_deadline_begin"
external deadline_end : unit -> unit = "caml_robdd_deadline_end"
external deadline_last_snapshot : unit ->
  int64 * int64 * int64 * int64 * int64 * int64 * int64 * int64 * int64 * int64 * int64 * int * bool * bool * bool
  = "caml_robdd_deadline_last_snapshot"
external deadline_clear_snapshot : unit -> unit = "caml_robdd_deadline_clear_snapshot"
let with_deadline ~seconds run =
  if not(Float.is_finite seconds) || seconds<0. then invalid_arg "ROBDD deadline duration";
  deadline_begin seconds;
  Fun.protect ~finally:deadline_end run

type t
external constant : int -> bool -> t = "caml_robdd_constant"
external node : int -> int -> t -> t -> t = "caml_robdd_node"
external equal : t -> t -> bool = "caml_robdd_equal"
external top : t -> int = "caml_robdd_top"
external truth : t -> bool = "caml_robdd_truth"
external children : t -> t * t = "caml_robdd_children"
external count : int array -> t -> int = "caml_robdd_count"
external node_id : t -> nativeint = "caml_robdd_node_id"
external count_nodes : t -> int = "caml_robdd_count_nodes"
external live_handles : unit -> int = "caml_robdd_live_handles"
external not_ : t -> t = "caml_robdd_not"
external boolean : int -> t -> t -> t = "caml_robdd_boolean"
external multi_and : int -> t array -> t = "caml_robdd_multi_and"
external remove_variables : int -> t -> int array -> t = "caml_robdd_remove_variables"
external rename_variables : int -> t -> int array -> int array -> t * int array
  = "caml_robdd_rename_variables"
let and_ a b = boolean 0 a b
let or_ a b = boolean 1 a b
external node_calls : unit -> int = "caml_robdd_node_calls"
external external_calls : unit -> int = "caml_robdd_external_calls"
external c68_profile_reset : unit -> unit = "caml_robdd_c68_profile_reset"
external c68_profile_snapshot : unit -> int64 array = "caml_robdd_c68_profile_snapshot"
external c68_cache_clear : bool -> unit = "caml_robdd_c68_cache_clear"
external c68_cache_stats : bool -> int64 array = "caml_robdd_c68_cache_stats"

external and_exists_bounded : t -> t -> int array -> int -> t option = "caml_robdd_and_exists_bounded"

external and_exists : int -> t -> t -> int array -> t = "caml_robdd_and_exists"
external and_exists_flip : t -> t -> int array -> int array -> t = "caml_robdd_and_exists_flip"
external and_exists_flip_bounded : t -> t -> int array -> int array -> int -> t option = "caml_robdd_and_exists_flip_bounded"
external c68_and_exists_cache_stats : bool -> int64 array = "caml_robdd_c68_and_exists_cache_stats"

external polarity_flip : int -> t -> int array -> t = "caml_robdd_polarity_flip"

external c68mt_init : int -> int -> unit = "caml_robdd_c68mt_init"
external c68mt_collect : unit -> unit = "caml_robdd_c68mt_collect"
external c68mt_stats : unit -> int64 array = "caml_robdd_c68mt_stats"

external swap_adjacent : t -> t = "caml_robdd_swap_adjacent"

external count_exact : int array -> t -> string * int = "caml_robdd_count_exact"

external intersects : t -> t -> bool = "caml_robdd_intersects"

external restrict_constants : t -> int array -> int array -> t = "caml_robdd_restrict_constants"

external and_exists_many : t -> t array -> int array -> t array = "caml_robdd_and_exists_many"

external project_assign : t -> t -> t -> t -> int array -> t option = "caml_robdd_project_assign"
external project_rename : t -> t -> int array -> (int array * int array) -> int -> t option option = "caml_robdd_project_rename"

external and_exists_many_bounded : t -> t array -> int array -> int -> t array = "caml_robdd_and_exists_many_bounded"
