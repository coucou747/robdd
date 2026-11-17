open Status
let sha=Hash.sha
let run_pt ?properties ?generic_formula path config =
 Config.validate config;
 let start=Unix.gettimeofday() in
 let check()=if Unix.gettimeofday()-.start > config.Config.timeout then fail Timeout "solver wall time exceeded" in
 let net=Pnml.parse path in check();
 let parsed=Unix.gettimeofday() in
 if config.strategy="explicit" then begin
   if config.exam<>"StateSpace" && config.exam<>"ReachabilityDeadlock" then fail Unsupported "explicit strategy supports StateSpace and ReachabilityDeadlock";
   let graph=Explicit.explore ~check ~bound:config.bound net in
   let deadlocks=Array.fold_left(fun n e->if e=[] then n+1 else n) 0 graph.edges in
   let witness=if config.exam="ReachabilityDeadlock" then
     let index=ref None in Array.iteri(fun i es->if es=[] && !index=None then index:=Some i)graph.edges;
     match !index with None->`Null | Some i->`Assoc["transitions",`List(List.map(fun id->`String id)(Explicit.trace graph i))]
     else `Null in
   let finished=Unix.gettimeofday() in
   `Assoc["trace",witness;"states",`String(string_of_int(Array.length graph.states));"deadlocks",`String(string_of_int deadlocks);
     "verdicts",`Assoc(if config.exam="ReachabilityDeadlock" then ["deadlock",`Bool(deadlocks>0)] else []);
     "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float 0.;"solve",`Float(finished-.parsed);"properties",`Float 0.;"count_exact",`Float 0.]]
 end else begin
   Unix.putenv "ROBDD_C68MT_MEMORY_LIMIT" (string_of_int (Config.memory_bytes config.memory / 4 * 3));
   let module B=Robdds.C68MT.Make(struct let workers=config.workers let segments=64 end)(Symbolic.V) in
   let module S=Symbolic.Make(B) in
   let module P=Property.Make(B) in
   let model=S.compile net config in check();
   let prepared=Unix.gettimeofday() in
   let reached=S.explore ~check model in
   let solved=Unix.gettimeofday() in
   let ltl_diagnostics=ref `Null and trace=ref `Null and diagnostics_seconds=ref 0. in
   let verdicts=match config.exam with
   | "StateSpace"->[]
   | "ReachabilityDeadlock"->
     let started=Unix.gettimeofday() in
     let deadlocks=S.deadlocks model reached in
     let witness=S.witness ~check model ~reached ~target:deadlocks in
     trace:=(match witness with None->`Null | Some(transitions,markings)->`Assoc[
       "transitions",`List(List.map(fun id->`String id)transitions);
       "markings",`List(List.map(fun m->`List(Array.to_list(Array.map(fun n->`String(Z.to_string n))m)))markings)]);
     diagnostics_seconds:=Unix.gettimeofday()-.started;
     ["deadlock",`Bool(not(B.equals B.f deadlocks))]
   | "OneSafe" | "StableMarking" | "QuasiLiveness" | "Liveness" as exam->
     let verdict=match generic_formula with
     | Some formula->
       Property.validate net formula;
       let states=P.evaluate ~check model reached formula in
       not(B.equals B.f (B.(&&&) states model.initial))
     | None->match exam with
     | "OneSafe" -> Array.for_all(fun (p:Petri.place)->
       let f=Property.AG(Property.Le(Property.Tokens[p.id],Property.Constant Z.one)) in
       let r=P.evaluate ~check model reached f in B.equals model.initial (B.(&&&) model.initial r)) net.places
     | "StableMarking" ->Array.exists(fun (p:Petri.place)->
       let c=Property.Tokens[p.id] and k=Property.Constant p.initial in
       let r=P.evaluate ~check model reached (Property.AG(Property.And[Property.Le(c,k);Property.Le(k,c)])) in
       not(B.equals B.f (B.(&&&) model.initial r))) net.places
     | _ ->Array.for_all(fun (tr:Petri.transition)->
       let f=Property.EF(Property.Fireable[tr.id]) in
       let f=if exam="Liveness" then Property.AG f else f in
       let r=P.evaluate ~check model reached f in not(B.equals B.f (B.(&&&) model.initial r))) net.transitions in
     [exam,`Bool verdict]
   | "LTLCardinality" | "LTLFireability" ->
     let path=match properties with None->fail Invalid_input "--properties is required" | Some p->p in
     let verdicts,diagnostics=Ltl.solve ~check ~variables:(2*List.length model.vars) ~bound:config.bound net path in
     ltl_diagnostics:=diagnostics;verdicts
   | "UpperBounds" ->
     let path=match properties with None->fail Invalid_input "--properties is required" | Some p->p in
     let queries=Property.bounds path in
     List.iter(fun (_,ids)->List.iter(fun id->ignore(Petri.place_index net id))ids)queries;
     let maxima=List.map(fun (id,places)->id,places,ref Z.zero) queries in
     B.iter(fun bindings->check();let marking=S.decode model(fun v->List.assoc v bindings) in
       List.iter(fun (_,places,best)->let n=List.fold_left(fun acc id->Z.add acc marking.(Petri.place_index net id)) Z.zero places in best:=Z.max !best n) maxima) model.vars reached;
     List.map(fun (id,_,best)->id,`String(Z.to_string !best)) maxima
   | "CTLCardinality" | "CTLFireability" | "ReachabilityCardinality" | "ReachabilityFireability" ->
     let properties=match properties with None->fail Invalid_input "--properties is required" | Some path->Property.load path in
     List.map(fun (p:Property.t)->
       Property.validate net p.formula;
       let states=P.evaluate ~check model reached p.formula in
       p.id,`Bool(not(B.equals B.f (B.(&&&) states model.initial)))) properties
   | exam->fail Unsupported ("exam "^exam^"; verified conversion/product unavailable") in
   let count_start=Unix.gettimeofday() in
   let states=B.count_exact model.vars reached in
   let deadlocks=B.count_exact model.vars (S.deadlocks model reached) in
   check();let counted=Unix.gettimeofday() in
   let native=Robdds.C68MT.stats() and nodes=B.count_nodes reached in
   let i64 n=`Intlit(Int64.to_string n) in
   let native_stats=`Assoc["memory_bytes",i64 native.memory_bytes;"peak_bytes",i64 native.peak_bytes;
     "memory_limit",i64 native.memory_limit;"collections",i64 native.collections;"gc_ns",i64 native.gc_ns;
     "operations",i64 native.operations;"live_nodes",i64 native.live_nodes;"tasks",i64 native.tasks;
     "helped_tasks",i64 native.helped_tasks;"refused_reservations",i64 native.refused_reservations;
     "workers",`List(Array.to_list(Array.map(fun (w:Robdds.C68MT.worker_stats)->`Assoc[
       "cpu_id",`Int w.cpu_id;"cpu_ns",i64 w.cpu_ns;"executed_tasks",i64 w.executed_tasks])native.worker_stats))] in
   check();let finished=Unix.gettimeofday() in
   `Assoc["states",`String states;"deadlocks",`String deadlocks;"verdicts",`Assoc verdicts;
     "trace",!trace;
     "ltl",!ltl_diagnostics;
     "converter_lock_sha256",(if Sys.file_exists "data_mcc/converters.json" then `String(Hash.sha "data_mcc/converters.json") else `Null);
     "variables",`Int(2*List.length model.vars);"nodes",`Int nodes;
     "native_stats",native_stats;
     "native_peak_bytes",i64 native.peak_bytes;
     "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(prepared-.parsed);"solve",`Float(solved-.prepared);"properties",`Float(max 0. (count_start-.solved-. !diagnostics_seconds));"diagnostics",`Float(!diagnostics_seconds+.finished-.counted);"count_exact",`Float(counted-.count_start)]]
 end

let run ?properties path config =
 try run_pt ?properties path config with
 | Error(Unsupported,message) when String.starts_with ~prefix:"colored or unknown net type" message ->
   Import.with_pt path properties config.Config.exam (fun path properties generic_formula->run_pt ?properties ?generic_formula path config)
