exception Deadline_exceeded = C_native.Deadline_exceeded
let with_deadline = C_native.with_deadline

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

let deadline_snapshot () =
  let scope_id, started_ns, requested_until_ns, until_ns, ended_ns, expired_at_ns,
      raised_scope_id, raised_at_ns, raised_scope_started_ns, raised_scope_requested_until_ns,
      raised_scope_until_ns, expired_by_worker, expired, raised_scope_expired, valid =
    C_native.deadline_last_snapshot () in
  {scope_id; started_ns; requested_until_ns; until_ns; ended_ns; expired_at_ns;
   raised_scope_id; raised_at_ns; raised_scope_started_ns; raised_scope_requested_until_ns;
   raised_scope_until_ns; expired_by_worker; expired; raised_scope_expired; valid}

let clear_deadline_snapshot = C_native.deadline_clear_snapshot

let operation_check=Domain.DLS.new_key(fun()->ref((fun()->()),true))

(** One shared native manager per process. Reapplying the functor requires
    exactly the same configuration. [workers=1] provides the sequential mode. *)
module Make (Config : sig val workers : int val segments : int end)
    (Var : Intf.IndexedVariable) : sig
      include Intf.S with type var = Var.t

      (** Direct cofactor; preparing a partial application reuses the bindings. *)
      val restrict_constants : (var * bool) list -> t -> t

      (** Nonempty intersection without constructing its BDD. *)
      val intersects : t -> t -> bool

      (** Project a source batch against a common root using one native context. *)
      val and_exists_many_bounded : work:int -> VarsSet.t -> t -> t array -> t array
      val and_exists_many : VarsSet.t -> t -> t array -> t array
      val and_exists_assign : VarsSet.t -> t -> t -> t -> t
      val and_exists_assign_except : VarsSet.t -> t -> t -> t -> t -> t
      val and_exists_flip_bounded : work:int -> VarsSet.t -> var VarsMap.t -> t -> t -> t option
      val and_exists_bounded : work:int -> VarsSet.t -> t -> t -> t option
      val with_native_operation_check : check:(unit -> unit) -> (unit -> 'a) -> 'a
      val with_operation_check : check:(unit -> unit) -> (unit -> 'a) -> 'a
      val close_below : level:int -> close:(check:(unit -> unit) -> t -> t) ->
        t -> (t * int * int) option
      val rename_with_zeros : mapping:(var * var) list -> zeros:var list -> t -> t
      val rename_with_zeros_many : ?on_root:(int -> t -> unit) ->
        mapping:(var * var) list -> zeros:var list -> t list -> t list
      val count_exact_with_nodes : var list -> t -> string * int
    end = struct
  let () = C_native.c68mt_init Config.workers Config.segments
  include C_adapter.Make(struct let version = 7 end)(Var)
  let check_operation ()= fst !(Domain.DLS.get operation_check) ()
  let use_native ()= snd !(Domain.DLS.get operation_check)
  let scoped_operation_check ~native ~check run =
    let slot=Domain.DLS.get operation_check in
    let previous= !slot in
    Fun.protect ~finally:(fun()->slot:=previous) (fun()->slot:=(check,native);check();run())
  let with_operation_check ~check run = scoped_operation_check ~native:false ~check run
  let with_native_operation_check ~check run = scoped_operation_check ~native:true ~check run
  let and_exists_assign set a b assigned =
    and_exists_assign ~native:(use_native()) ~check:check_operation set a b assigned
  let and_exists_assign_except set a b assigned known =
    and_exists_assign_except ~native:(use_native()) ~check:check_operation set a b assigned known
  let close_below ~level ~close root = close_below ~check:check_operation ~level ~close root
  let rename_with_zeros_many ?on_root ~mapping ~zeros roots =
    rename_with_zeros_many ~check:check_operation ?on_root ~mapping ~zeros roots
  let rename_with_zeros ~mapping ~zeros root =
    match rename_with_zeros_many ~mapping ~zeros [root] with
    | [result]->result | _->assert false
end

(** Collect dead nodes and clear computation caches, preserving held roots. *)
let collect = C_native.c68mt_collect

(** Global header and per-segment counters; see [C68MT.stats]. *)
type cache_stats = {
  hits_new : int64; hits_old : int64; misses : int64; promotions : int64;
  rotations : int64; evictions : int64; new_entries : int64; old_entries : int64;
  bytes : int64; lock_wait_ns : int64; lock_contentions : int64; max_lock_wait_ns : int64;
}
type segment_stats = {
  make_calls : int64; unique_hits : int64; insertions : int64; live_nodes : int64;
  probes : int64; max_probe : int64; lock_wait_ns : int64;
  hits_new : int64; hits_old : int64; misses : int64; promotions : int64;
  rotations : int64; evictions : int64; new_entries : int64; old_entries : int64;
  cache_bytes : int64; caches : cache_stats array;
  unique_lock_wait_ns : int64; unique_lock_contentions : int64; unique_max_lock_wait_ns : int64;
}
type work_stats = {
  and_calls : int64; and_exists_calls : int64; make_calls : int64;
  binary_retains : int64; binary_releases : int64;
  preflight_calls : int64; preflight_lookups : int64; preflight_hits : int64;
}
type activity_stats = {
  work : work_stats; join_calls : int64; join_parks : int64; join_wait_ns : int64;
  pool_waits : int64; pool_wait_ns : int64;
}
type worker_stats = { executed_tasks : int64; cpu_ns : int64; activity : activity_stats; cpu_id : int; local_interned : int64 }
type context_stats = {
  comparisons : int64; changes : int64; cleared_entries : int64; clear_ns : int64;
  capacity : int64; count : int64; bytes : int64; replacements : int64; refused : int64;
}
type statistics = {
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
let stats () =
  let a = C_native.c68mt_stats () in
  let segment_count=Int64.to_int a.(14) and worker_count=Int64.to_int a.(13) in
  let cache_count=5 in
  let segment_width=16+cache_count*9 and lock_width=(cache_count+1)*3 in
  let tail=16+segment_count*segment_width+worker_count*2 in
  let details=tail+6 in
  assert(a.(details)=5L);
  let locks=details+2 in
  let activities=locks+segment_count*lock_width in
  let contexts=activities+(worker_count+1)*13 in
  let placement=contexts+(cache_count-1)*4 in
  let context_extra=placement+3+2*worker_count in
  let variants=context_extra+5*(cache_count-1) in
  let activity lane =
    let p=activities+lane*13 in
    { work={and_calls=a.(p); and_exists_calls=a.(p+1); make_calls=a.(p+2);
        binary_retains=a.(p+3); binary_releases=a.(p+4);
        preflight_calls=a.(p+5); preflight_lookups=a.(p+6); preflight_hits=a.(p+7)};
      join_calls=a.(p+8); join_parks=a.(p+9); join_wait_ns=a.(p+10);
      pool_waits=a.(p+11); pool_wait_ns=a.(p+12) } in
  let segments = Array.init (Int64.to_int a.(14)) (fun i ->
    let p = 16 + i * 16 in
    { make_calls=a.(p); unique_hits=a.(p+1); insertions=a.(p+2); live_nodes=a.(p+3);
      probes=a.(p+4); max_probe=a.(p+5); lock_wait_ns=a.(p+6);
      unique_lock_wait_ns=a.(locks+i*lock_width); unique_lock_contentions=a.(locks+i*lock_width+1);
      unique_max_lock_wait_ns=a.(locks+i*lock_width+2);
      hits_new=a.(p+7); hits_old=a.(p+8); misses=a.(p+9); promotions=a.(p+10);
      rotations=a.(p+11); evictions=a.(p+12); new_entries=a.(p+13);
      old_entries=a.(p+14); cache_bytes=a.(p+15);
      caches=Array.init cache_count (fun c ->
        let p=16+segment_count*16+worker_count*2+(i*cache_count+c)*9 in
        let lock=locks+i*lock_width+(c+1)*3 in
        { lock_wait_ns=a.(lock); lock_contentions=a.(lock+1); max_lock_wait_ns=a.(lock+2);
          hits_new=a.(p); hits_old=a.(p+1); misses=a.(p+2); promotions=a.(p+3);
          rotations=a.(p+4); evictions=a.(p+5); new_entries=a.(p+6); old_entries=a.(p+7); bytes=a.(p+8) }) }) in
  { batch_calls=a.(variants);batch_sources=a.(variants+1);assign_calls=a.(variants+2);
    assign_except_calls=a.(variants+3);rename_calls=a.(variants+4);bounded_flip_calls=a.(variants+5);
    socket_id=Int64.to_int a.(placement); socket_physical_cores=Int64.to_int a.(placement+1);
    socket_logical_cpus=Int64.to_int a.(placement+2);
    metrics_enabled=a.(details+1)<>0L; caller_activity=activity 0;
    context_stats=Array.init (cache_count-1) (fun i -> let p=contexts+i*4 in
      { comparisons=a.(p); changes=a.(p+1); cleared_entries=a.(p+2); clear_ns=a.(p+3);
        capacity=a.(context_extra+5*i);count=a.(context_extra+5*i+1);bytes=a.(context_extra+5*i+2);
        replacements=a.(context_extra+5*i+3);refused=a.(context_extra+5*i+4) });
    slabs=a.(tail); free_slots=a.(tail+1); free_slot_bytes=a.(tail+2); node_bytes=a.(tail+3);
    recovery_pause_ns=a.(tail+4); recovery_wait_ns=a.(tail+5);
    memory_bytes=a.(0); peak_bytes=a.(1); memory_limit=a.(2);
    refused_reservations=a.(3); collections=a.(4); old_purges=a.(5);
    new_purges=a.(6); gc_ns=a.(7); reclaimed_bytes=a.(8);
    tasks=a.(9); helped_tasks=a.(10); duplicate_creations=a.(11);
    operations=a.(12); workers=Int64.to_int a.(13); live_nodes=a.(15); segments;
    worker_stats=Array.init (Int64.to_int a.(13)) (fun i ->
      let p = 16 + Array.length segments * 16 + i * 2 in
      { executed_tasks=a.(p); cpu_ns=a.(p+1); activity=activity (i+1); cpu_id=Int64.to_int a.(placement+3+i); local_interned=a.(placement+3+worker_count+i) }) }
