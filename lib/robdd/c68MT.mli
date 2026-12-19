(** 65,536 variables (indices 0 through 65,535), with 32-byte native nodes.
    One shared native manager per process. Reapplying the functor requires
    exactly the same configuration. [workers=1] provides the sequential mode. *)
module Make (Config : sig val workers : int val segments : int end)
    (Var : Intf.IndexedVariable) : sig
      include Intf.S with type var = Var.t

      (** Nonempty intersection without constructing its BDD. *)
      val restrict_constants : (var * bool) list -> t -> t
      val intersects : t -> t -> bool
      val and_exists_bounded : work:int -> VarsSet.t -> t -> t -> t option

      (** Exact assignments and physical decision nodes. Uses one native traversal
          when the variable universe fits the compact exact counter. *)
      val count_exact_with_nodes : var list -> t -> string * int
    end

(** Collect dead nodes and clear computation caches, preserving held roots. *)
val collect : unit -> unit

(** Global header and per-segment counters; see [C68MT.stats]. *)
type cache_stats = private {
  hits_new : int64; hits_old : int64; misses : int64; promotions : int64;
  rotations : int64; evictions : int64; new_entries : int64; old_entries : int64;
  bytes : int64; lock_wait_ns : int64; lock_contentions : int64; max_lock_wait_ns : int64;
}
type segment_stats = private {
  make_calls : int64; unique_hits : int64; insertions : int64; live_nodes : int64;
  probes : int64; max_probe : int64; lock_wait_ns : int64;
  hits_new : int64; hits_old : int64; misses : int64; promotions : int64;
  rotations : int64; evictions : int64; new_entries : int64; old_entries : int64;
  cache_bytes : int64; caches : cache_stats array;
  unique_lock_wait_ns : int64; unique_lock_contentions : int64; unique_max_lock_wait_ns : int64;
}
type work_stats = private {
  and_calls : int64; and_exists_calls : int64; make_calls : int64;
  binary_retains : int64; binary_releases : int64;
  preflight_calls : int64; preflight_lookups : int64; preflight_hits : int64;
}
type activity_stats = private {
  work : work_stats; join_calls : int64; join_parks : int64; join_wait_ns : int64;
  pool_waits : int64; pool_wait_ns : int64;
}
type worker_stats = private { executed_tasks : int64; cpu_ns : int64; activity : activity_stats; cpu_id : int; local_interned : int64 }
type context_stats = private {
  comparisons : int64; changes : int64; cleared_entries : int64; clear_ns : int64;
}
type statistics = private {
  memory_bytes : int64; peak_bytes : int64; memory_limit : int64;
  refused_reservations : int64; collections : int64; old_purges : int64;
  new_purges : int64; gc_ns : int64; reclaimed_bytes : int64;
  tasks : int64; helped_tasks : int64; duplicate_creations : int64;
  operations : int64; workers : int; live_nodes : int64;
  segments : segment_stats array; worker_stats : worker_stats array;
  slabs : int64; free_slots : int64; free_slot_bytes : int64; node_bytes : int64;
  recovery_pause_ns : int64; recovery_wait_ns : int64;
  metrics_enabled : bool; caller_activity : activity_stats; context_stats : context_stats array;
  socket_id : int; socket_physical_cores : int; socket_logical_cpus : int;
}
val stats : unit -> statistics
