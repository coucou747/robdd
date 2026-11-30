module V = struct
  type t = int
  let compare = Int.compare
  let equal = Int.equal
  let pp = Format.pp_print_int
  let index i = 255-i
end
module Config = struct let workers = 4 let segments = 16 end
module B = Robdds.C68MT.Make(Config)(V)
module B2 = Robdds.C68MT.Make(Config)(V)
module S = Robdds.C68.Make(V)
let test () =
  let module B = B in
  let open B in
  let root = (asserttrue 0 &&& assertfalse 250) ||| (asserttrue 1 &&& asserttrue 255) in
  let reference = S.((asserttrue 0 &&& assertfalse 250) ||| (asserttrue 1 &&& asserttrue 255)) in
  let vars = [0;1;250;255] in
  let check root reference =
    assert(count vars root = S.count vars reference);
    let exact,nodes=count_exact_with_nodes vars root in
    assert(exact=S.count_exact vars reference);
    assert(nodes=count_nodes root);
    for mask=0 to 15 do
      let get v =
        let rec bit i = function [] -> false | x::xs -> if x=v then mask land (1 lsl i) <> 0 else bit (i+1) xs in
        bit 0 vars in
      assert(fetch get root = S.fetch get reference)
    done
  in
  check root reference;
  check (not' root) (S.not' reference);
  assert(equals (conj [root;root;t;root]) root);
  List.iter (fun selected ->
    let result = and_exists (VarsSet.from_list selected) root (not' (asserttrue 0)) in
    let expected = S.and_exists (S.VarsSet.from_list selected) reference (S.not' (S.asserttrue 0)) in
    check result expected;
    check (polarity_flip selected root) (S.polarity_flip selected reference)
  ) [[];[0];[250];[255;1];[0;1;250;255]];
  check (remove_variables (VarsSet.singleton 250) root) (S.remove_variables (S.VarsSet.singleton 250) reference);
  let renamed = rename_variables (VarsMap.from_list [0,2;1,3]) root in
  assert(count [2;3;250;255] renamed = count vars root);
  let before=Robdds.C68MT.stats () in
  assert(before.node_bytes=32L);
  assert(Array.for_all (fun (s:Robdds.C68MT.segment_stats) -> Array.length s.caches=4) before.segments);
  Robdds.C68MT.collect(); check root reference;
  for i=0 to 29 do
    let selected=if i mod 2=0 then [0;250] else [1;255] in
    let out=polarity_flip selected root in
    assert(equals root (polarity_flip selected out));
    ignore(and_exists (VarsSet.from_list selected) root out);
    if i mod 5=0 then Robdds.C68MT.collect();
    if i mod 7=0 then Gc.full_major ()
  done
let native_transforms () =
  let open B in
  let root = (asserttrue 0 &&& assertfalse 250) ||| (asserttrue 1 &&& asserttrue 255) in
  let before = Robdds.C_stats.external_calls () in
  let removed = remove_variables (VarsSet.singleton 250) root in
  assert (Robdds.C_stats.external_calls () - before = 1);
  assert (equals removed (asserttrue 0 ||| (asserttrue 1 &&& asserttrue 255)));
  let before = Robdds.C_stats.external_calls () in
  let renamed = rename_variables (VarsMap.from_list [0,2;1,3]) root in
  assert (Robdds.C_stats.external_calls () - before = 1);
  assert (equals renamed ((asserttrue 2 &&& assertfalse 250) ||| (asserttrue 3 &&& asserttrue 255)));
  let x = asserttrue 249 &&& asserttrue 255 in
  assert (equals (rename_variables (VarsMap.from_list [249,250]) x) (asserttrue 250 &&& asserttrue 255));
  let y = asserttrue 250 &&& asserttrue 255 in
  assert (equals (rename_variables (VarsMap.from_list [250,249]) y) x);
  let invalid map = try ignore(rename_variables (VarsMap.from_list map) x); false with Invalid_argument _ -> true in
  assert (invalid [249,255]);
  assert (invalid [249,255;255,249]);
  (* Removed metadata is excluded from actual-support validation. *)
  let stale = remove_variables (VarsSet.singleton 249) x in
  assert (equals (rename_variables (VarsMap.from_list [249,255;255,254]) stale) (asserttrue 254));
  Robdds.C68MT.collect ();
  assert (count [2;3;250;255] renamed = count [0;1;250;255] root)

let bounded_and_exists () =
  let open B in
  let left=conj (List.init 30 (fun i -> equal_var (2*i) (2*i+1))) in
  let right=conj (List.init 30 (fun i -> equal_var (2*i+1) (2*i+2))) in
  let middle=VarsSet.from_list (List.init 30 (fun i -> 2*i+1)) in
  assert(Option.is_none (and_exists_bounded ~work:1 middle left right));
  let bounded=Option.get (and_exists_bounded ~work:10_000 middle left right) in
  let expected=conj (List.init 30 (fun i -> equal_var (2*i) (2*i+2))) in
  assert(equals bounded expected);
  assert(equals (and_exists middle left right) expected)

let fused_and_exists () =
  let open B in
  let pairs=List.init 24 (fun i -> 2*i,2*i+1) in
  let left=conj (List.map (fun (a,b) -> equal_var a b) pairs) in
  let right=disj (List.map (fun (a,_) -> asserttrue a) pairs) in
  let vars=VarsSet.from_list (List.map fst pairs) in
  let map=VarsMap.from_list (List.map (fun (a,b) -> b,a) pairs) in
  let expected=rename_variables map (and_exists vars left right) in
  let operations=Robdds.C_stats.external_calls () in
  let actual=and_exists_flip vars map left right in
  assert(Robdds.C_stats.external_calls ()-operations=1);
  assert(equals actual expected);
  let context ()=(Robdds.C68MT.stats ()).context_stats.(2) in
  let before=context () in
  ignore(and_exists vars left right);
  assert(equals actual (and_exists_flip vars map right left));
  let after=context () in
  assert(after.comparisons=Int64.succ before.comparisons && after.changes=before.changes);
  let reduced_map=VarsMap.remove 1 map in
  let expected=rename_variables reduced_map (and_exists vars left right) in
  assert(equals expected (and_exists_flip vars reduced_map left right));
  assert((context ()).changes=Int64.succ after.changes)

let () =
  bounded_and_exists ();
  fused_and_exists ();
  native_transforms ();
  test ();
  let worker=Domain.spawn test in test (); Domain.join worker;
  let mismatch = try
    let module Bad=Robdds.C68MT.Make(struct let workers=2 let segments=16 end)(V) in
    ignore Bad.t; false
  with Invalid_argument _ -> true in
  assert mismatch;
  Gc.full_major (); Gc.full_major (); Robdds.C68MT.collect();
  let stats=Robdds.C68MT.stats () in
  assert(stats.workers=4 && stats.live_nodes=0L && stats.collections>0L);
  assert(stats.memory_bytes<=stats.memory_limit && stats.peak_bytes<=stats.memory_limit);
  assert(stats.recovery_pause_ns>=stats.gc_ns && stats.recovery_wait_ns<=stats.recovery_pause_ns);
  assert(Array.length stats.worker_stats=4 && stats.tasks>0L);
  assert(stats.socket_id>=0 && stats.socket_physical_cores>0 && stats.socket_logical_cpus>=stats.socket_physical_cores);
  let worker_cpus=Array.to_list(Array.map (fun (w:Robdds.C68MT.worker_stats) -> assert(w.cpu_id>=0); w.cpu_id) stats.worker_stats) in
  assert(List.length(List.sort_uniq Int.compare worker_cpus)=min stats.workers stats.socket_logical_cpus);
  Array.iter (fun (segment:Robdds.C68MT.segment_stats) ->
    let sum=Array.fold_left (fun total (cache:Robdds.C68MT.cache_stats) ->
      assert(cache.max_lock_wait_ns<=cache.lock_wait_ns);
      Int64.add total cache.lock_wait_ns) segment.unique_lock_wait_ns segment.caches in
    assert(sum=segment.lock_wait_ns)
  ) stats.segments;
  Array.iter (fun (context:Robdds.C68MT.context_stats) -> assert(context.changes<=context.comparisons)) stats.context_stats;
  let check_activity (activity:Robdds.C68MT.activity_stats) =
    assert(activity.work.preflight_hits<=activity.work.preflight_lookups);
    assert(activity.work.preflight_lookups<=activity.work.preflight_calls) in
  check_activity stats.caller_activity;
  Array.iter (fun (worker:Robdds.C68MT.worker_stats) -> check_activity worker.activity;
    assert(worker.local_interned>=0L);
    if not stats.metrics_enabled then assert(worker.local_interned=0L)) stats.worker_stats;
  if stats.metrics_enabled then assert(stats.caller_activity.work.make_calls>0L)
