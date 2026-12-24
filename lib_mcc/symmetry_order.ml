let ranks places families =
  let rank=Array.make places (-1) and next=ref 0 in
  let add place=
    if rank.(place)<0 then begin
      rank.(place)<- !next;
      incr next
    end in
  List.iter(fun family->Array.iter(Array.iter add)family.Symmetry.members)families;
  Array.iteri(fun p _->add p)rank;
  rank

let candidate net (config:Config.t) plan families =
  let rank=ranks (Array.length net.Petri.places) families in
  let by_rank places =
    Array.fold_left(fun best p->min best rank.(p)) max_int places in
  match plan with
  | Symbolic.Legacy layout->
    let baseline=Symbolic.legacy_groups layout in
    let groups=List.stable_sort(fun a b->Int.compare (by_rank a) (by_rank b))baseline in
    if groups=baseline then None else Some(Symbolic.Legacy (Symbolic.with_legacy_group_order layout groups))
  | Symbolic.Reduced(reduction,layout,timings)->
    let groups=Array.init(Array.length (Reduction.groups reduction))Fun.id in
    let priorities=Array.map(fun g->by_rank g.Reduction.places)(Reduction.groups reduction) in
    Array.stable_sort(fun a b->Int.compare priorities.(a) priorities.(b))groups;
    let baseline,positions=
      if List.mem config.order ["bit-interleaved";"transition-interleaved"] then
        Layout.bit_order layout,Transition_order.bit_interleave
          (Array.map Z.to_int layout.Layout.widths) groups
      else
        let positions=Array.to_list groups |> List.concat_map(fun g->
          List.init(Z.to_int layout.widths.(g))(fun b->g,b)) in
        (Array.to_list(Array.mapi(fun g width->List.init(Z.to_int width)(fun b->g,b))layout.widths)
         |> List.concat),positions in
    if positions=baseline then None
    else Some(Symbolic.Reduced(reduction,{layout with positions=Some positions},timings))

type measurement = {
  preparation_nodes : int;
  preparation_operations : int;
  reached_nodes : int;
  peak_native_nodes : int;
  elapsed_seconds : float;
}

let improves ~baseline candidate =
  candidate.preparation_operations<=baseline.preparation_operations &&
  candidate.preparation_nodes+candidate.reached_nodes <
    baseline.preparation_nodes+baseline.reached_nodes

let to_json m =
  `Assoc["preparation_nodes",`Int m.preparation_nodes;
    "preparation_operations",`Int m.preparation_operations;"sample_reached_nodes",`Int m.reached_nodes;
    "peak_native_nodes",`Int m.peak_native_nodes;
    "elapsed_seconds",`Float m.elapsed_seconds]

exception Probe_limit of string

let measure_c68mt ?(seconds=1.) ?event_indices ~check net config plan =
  let started=Unix.gettimeofday() in
  let limit=started+.seconds in
  let operations=ref 0 and peak_native_nodes=ref 0 and native_start=ref 0L in
  let check ()=
    check();
    if Unix.gettimeofday()>=limit then raise(Probe_limit "wall_time") in
  let observe ()=
    let stats=Robdds.C68MT.stats() in
    peak_native_nodes:=max !peak_native_nodes (Int64.to_int stats.live_nodes);
    let ceiling=min (Int64.div stats.memory_limit 2L) (Int64.mul 6L (Int64.shift_left 1L 30)) in
    if stats.memory_bytes > ceiling then raise(Probe_limit "native_memory") in
  let tick ()=
    incr operations;
    if !operations land 255=0 then begin
      check();
      observe()
    end in
  (* Initialize with the same process-wide limit and worker count as the real
     solve. C68MT has one manager per process, so the subsequent solver reuses
     this manager; collection between A and B clears dead probe nodes/caches. *)
  let budget=Config.memory_bytes config.Config.memory/4*3 in
  Unix.putenv "ROBDD_C68MT_MEMORY_LIMIT" (string_of_int budget);
  if config.diagnostics || config.profile_robdd_ops then Unix.putenv "ROBDD_C68MT_METRICS" "1";
  let module Native=Robdds.C68MT.Make(struct let workers=config.Config.workers let segments=64 end)(Symbolic.V) in
  let module B=struct
    include Native
    let call f=tick();let result=f() in observe();result
    let asserttrue v=call(fun()->asserttrue v)
    let assertfalse v=call(fun()->assertfalse v)
    let assertvar v b=call(fun()->assertvar v b)
    let (&&&) a b=call(fun()->a &&& b)
    let (|||) a b=call(fun()->a ||| b)
    let conj xs=call(fun()->conj xs)
    let disj xs=call(fun()->disj xs)
    let equal_var a b=call(fun()->equal_var a b)
    let and_exists vs a b=call(fun()->and_exists vs a b)
    let and_exists_assign vs a b assigned=call(fun()->and_exists_assign vs a b assigned)
    let and_exists_flip vs map a b=call(fun()->and_exists_flip vs map a b)
    let remove_variables vs a=call(fun()->remove_variables vs a)
    let polarity_flip vs a=call(fun()->polarity_flip vs a)
    let rename_variables map a=call(fun()->rename_variables map a)
  end in
  let module S=Symbolic.Make(B) in
  let run ()=
    let check ()=check() in
    Native.with_native_operation_check ~check (fun()->
      native_start:=(Robdds.C68MT.stats()).operations;
      let model=S.Compile.compile_prepared ?event_indices ~check ~and_exists_assign:B.and_exists_assign
        ~backend:Config.C68mt plan net config in
      observe();
      let native_end=(Robdds.C68MT.stats()).operations in
      let preparation_operations=Int64.to_int(Int64.sub native_end !native_start) in
      let nodes=B.count_nodes in
      let preparation_nodes=Array.fold_left(fun count (e:S.event)->
        check();
        let count=count+nodes(S.Model.event_guard e)+nodes(S.Model.event_overflow e) in
        let count=match S.Model.event_update e with
          | S.Simple u->count+nodes u.assigned
          | S.Mixed u->count+nodes(S.Model.fixed_values u)
          | S.Local_relation _->count in
        if Symbolic.Deferred.is_val(S.Model.event_relation e) then
          count+nodes(Symbolic.Deferred.force(S.Model.event_relation e)) else count
      )(nodes(S.Model.initial model))(S.Model.events model) in
      observe();
      {preparation_nodes;preparation_operations;reached_nodes=0;peak_native_nodes= !peak_native_nodes;
       elapsed_seconds=Unix.gettimeofday()-.started}) in
  Fun.protect ~finally:(fun()->Gc.full_major();Robdds.C68MT.collect()) (fun()->
    try Robdds.C68MT.with_deadline ~seconds (fun()->run())
    with Robdds.C_native.Deadline_exceeded->raise(Probe_limit "native_deadline"))
