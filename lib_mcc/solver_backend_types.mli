(** Shared backend operations and explicit recursive solver callback types. Timeouts are
    durations in seconds; deadlines are absolute wall-clock times. A supplied [check]
    remains the caller's cancellation hook. *)

module type Bdd = sig
 include Robdds.Intf.S with type var=int
 val and_exists_flip_bounded : work:int -> VarsSet.t -> var VarsMap.t -> t -> t -> t option
 val and_exists_bounded : work:int -> VarsSet.t -> t -> t -> t option
 val and_exists_assign : VarsSet.t -> t -> t -> t -> t
 val and_exists_assign_except : VarsSet.t -> t -> t -> t -> t -> t
 val restrict_constants : (int * bool) list -> t -> t
  val and_exists_many_bounded : work:int -> VarsSet.t -> t -> t array -> t array
  val and_exists_many : VarsSet.t -> t -> t array -> t array
 val with_native_operation_check : check:(unit -> unit) -> (unit -> 'a) -> 'a
 val with_operation_check : check:(unit -> unit) -> (unit -> 'a) -> 'a
 val intersects : t -> t -> bool
 val checkpoint_schema : unit -> Symbolic.restart_schema option
 val clear_checkpoint : unit -> unit
 val save_reached : Symbolic.restart_schema -> t -> t Symbolic.block_checkpoint list -> unit
 val restore_reached : Symbolic.restart_schema -> t option
 val restore_closed : Symbolic.restart_schema -> string list array -> on_root:(int -> int -> t -> unit) -> unit option
 val close_below : level:int -> close:(check:(unit -> unit) -> t -> t) -> t -> (t * int * int) option
end

type pt_runner =
  ?properties:string -> ?generic_formula:Property.formula -> ?parse_step:string ->
  ?variable_fallback:(string list option -> exn -> Yojson.Safe.t) ->
  ?net_override:Petri.t -> ?seed_predicates:Property.formula list ->
  ?seed_bounds:(string * Z.t) list -> ?seed_total:Z.t ->
  ?allow_deadlock_prefix:bool -> ?start:float -> ?ltl_worker:bool ->
  ?cooperative_ctl:bool -> ?ltl_executable:string ->
  ?ltl_invariants:Property.formula list -> ?ltl_bounds:(string * Z.t) list ->
  string -> Config.t -> Yojson.Safe.t

type pt_entry = ?properties:string -> ?generic_formula:Property.formula ->
  ?parse_step:string -> ?start:float -> string -> Config.t -> Yojson.Safe.t
