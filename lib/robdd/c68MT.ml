(** One shared native manager per process. Reapplying the functor requires
    exactly the same configuration. [workers=1] provides the sequential mode. *)
module Make (Config : sig val workers : int val segments : int end)
    (Var : Intf.IndexedVariable) : Intf.S with type var = Var.t = struct
  let () = C_native.c68mt_init Config.workers Config.segments
  include C_adapter.Make(struct let version = 7 end)(Var)
end

(** Collect dead nodes and clear computation caches, preserving held roots. *)
let collect = C_native.c68mt_collect

(** Global header and per-segment counters; see [C68MT.stats]. *)
type cache_stats = {
  hits_new : int64; hits_old : int64; misses : int64; promotions : int64;
  rotations : int64; evictions : int64; new_entries : int64; old_entries : int64;
  bytes : int64;
}
type segment_stats = {
  make_calls : int64; unique_hits : int64; insertions : int64; live_nodes : int64;
  probes : int64; max_probe : int64; lock_wait_ns : int64;
  hits_new : int64; hits_old : int64; misses : int64; promotions : int64;
  rotations : int64; evictions : int64; new_entries : int64; old_entries : int64;
  cache_bytes : int64; caches : cache_stats array;
}
type worker_stats = { executed_tasks : int64; cpu_ns : int64 }
type statistics = {
  memory_bytes : int64; peak_bytes : int64; memory_limit : int64;
  refused_reservations : int64; collections : int64; old_purges : int64;
  new_purges : int64; gc_ns : int64; reclaimed_bytes : int64;
  tasks : int64; helped_tasks : int64; duplicate_creations : int64;
  operations : int64; workers : int; live_nodes : int64;
  segments : segment_stats array; worker_stats : worker_stats array;
  slabs : int64; free_slots : int64; free_slot_bytes : int64; node_bytes : int64;
  recovery_pause_ns : int64; recovery_wait_ns : int64;
}
let stats () =
  let a = C_native.c68mt_stats () in
  let segments = Array.init (Int64.to_int a.(14)) (fun i ->
    let p = 16 + i * 16 in
    { make_calls=a.(p); unique_hits=a.(p+1); insertions=a.(p+2); live_nodes=a.(p+3);
      probes=a.(p+4); max_probe=a.(p+5); lock_wait_ns=a.(p+6);
      hits_new=a.(p+7); hits_old=a.(p+8); misses=a.(p+9); promotions=a.(p+10);
      rotations=a.(p+11); evictions=a.(p+12); new_entries=a.(p+13);
      old_entries=a.(p+14); cache_bytes=a.(p+15);
      caches=Array.init 3 (fun c ->
        let p=16 + Int64.to_int a.(14)*16 + Int64.to_int a.(13)*2 + (i*3+c)*9 in
        { hits_new=a.(p); hits_old=a.(p+1); misses=a.(p+2); promotions=a.(p+3);
          rotations=a.(p+4); evictions=a.(p+5); new_entries=a.(p+6); old_entries=a.(p+7); bytes=a.(p+8) }) }) in
  let tail=16 + Array.length segments*43 + Int64.to_int a.(13)*2 in
  { slabs=a.(tail); free_slots=a.(tail+1); free_slot_bytes=a.(tail+2); node_bytes=a.(tail+3);
    recovery_pause_ns=a.(tail+4); recovery_wait_ns=a.(tail+5);
    memory_bytes=a.(0); peak_bytes=a.(1); memory_limit=a.(2);
    refused_reservations=a.(3); collections=a.(4); old_purges=a.(5);
    new_purges=a.(6); gc_ns=a.(7); reclaimed_bytes=a.(8);
    tasks=a.(9); helped_tasks=a.(10); duplicate_creations=a.(11);
    operations=a.(12); workers=Int64.to_int a.(13); live_nodes=a.(15); segments;
    worker_stats=Array.init (Int64.to_int a.(13)) (fun i ->
      let p = 16 + Array.length segments * 16 + i * 2 in
      { executed_tasks=a.(p); cpu_ns=a.(p+1) }) }
