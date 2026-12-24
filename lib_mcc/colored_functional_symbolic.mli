(** Exact state counting for certified functional colored patterns on C68MT. *)

module Color = Colored_pnml.Model

type pattern = Copy_ring | Increment_gate

(** Test whether the colored model has the supported checked structure. *)
val eligible : Color.t -> (int * int) list -> bool

(** Read the native manager's allocation and node diagnostics. *)
val native_details : unit -> (string * [> `Int of int ]) list

(** Compute exact state-space metrics using the caller's C68MT configuration. *)
val state_space :
  ?workers:int ->
  check:(unit -> unit) ->
  memory:int ->
  progress:(int -> unit) ->
  Color.t -> (int * int) list -> (Z.t * int * int) option
