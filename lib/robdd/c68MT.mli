(** Cooperative native deadlines, scoped to the caller and inherited by its
    workers. Nested scopes cannot extend an enclosing deadline. Cleanup and
    worker joins finish before [Deadline_exceeded] reaches OCaml. *)
exception Deadline_exceeded
val with_deadline : seconds:float -> (unit -> 'a) -> 'a

(** Details for the most recently closed native deadline scope on this domain.
    Times are monotonic nanoseconds. [requested_until_ns] is the requested
    expiry; [until_ns] is clamped by any enclosing scope. [expired] means a C
    poll observed the deadline before the scope closed. [valid] is false until
    a scope has closed. *)
type deadline_snapshot = {
  scope_id : int64;
  started_ns : int64;
  requested_until_ns : int64;
  until_ns : int64;
  ended_ns : int64;
  expired_at_ns : int64;
  raised_scope_id : int64;
  raised_at_ns : int64;
  raised_scope_started_ns : int64;
  raised_scope_requested_until_ns : int64;
  raised_scope_until_ns : int64;
  expired_by_worker : int;
  expired : bool;
  raised_scope_expired : bool;
  valid : bool;
}
val deadline_snapshot : unit -> deadline_snapshot
val clear_deadline_snapshot : unit -> unit

(** 65,536 variables (indices 0 through 65,535), with 32-byte native nodes.
    One shared native manager per process. Reapplying the functor requires
    exactly the same configuration. [workers=1] provides the sequential mode. *)
module Make (Config : sig val workers : int val segments : int end)
    (Var : Intf.IndexedVariable) : sig
      include Intf.S with type var = Var.t

      (** Direct cofactor; preparing a partial application reuses the bindings. *)
      val restrict_constants : (var * bool) list -> t -> t

      (** Nonempty intersection without constructing its BDD. *)
      val intersects : t -> t -> bool

      (** Project a source batch against a common root using one native context. *)
      val and_exists_many : VarsSet.t -> t -> t array -> t array

      (** A work budget per source. Return the completed prefix, in input order. *)
      val and_exists_many_bounded : work:int -> VarsSet.t -> t -> t array -> t array

      (** Project and install a constant cube in one traversal. General
          assignment formulas retain the conjunction fallback. *)
      val and_exists_assign : VarsSet.t -> t -> t -> t -> t

      (** Complete cubes exclude known targets during the projection. *)
      val and_exists_assign_except : VarsSet.t -> t -> t -> t -> t -> t
      val and_exists_flip_bounded : work:int -> VarsSet.t -> var VarsMap.t -> t -> t -> t option
      val and_exists_bounded : work:int -> VarsSet.t -> t -> t -> t option

      (** For callers using a native deadline, check around native projections
          while the C traversal polls its deadline and native memory budget. *)
      val with_native_operation_check : check:(unit -> unit) -> (unit -> 'a) -> 'a

      (** Nested, domain-local callbacks for traversals with custom checks. *)
      val with_operation_check : check:(unit -> unit) -> (unit -> 'a) -> 'a
      val close_below : level:int -> close:(check:(unit -> unit) -> t -> t) ->
        t -> (t * int * int) option
      val rename_with_zeros : mapping:(var * var) list -> zeros:var list -> t -> t
      val rename_with_zeros_many : ?on_root:(int -> t -> unit) ->
        mapping:(var * var) list -> zeros:var list -> t list -> t list

      (** Exact assignments and physical nodes; fused native counting for compact universes. *)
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
  capacity : int64; count : int64; bytes : int64; replacements : int64; refused : int64;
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
  batch_calls : int64; batch_sources : int64; assign_calls : int64; assign_except_calls : int64;
  rename_calls : int64; bounded_flip_calls : int64;
}
val stats : unit -> statistics
