open Status

let replace_pt_variant path =
 let needle="-PT-" and replacement="-COL-" in
 let n=String.length path and m=String.length needle in
 let rec replace i acc found =
   if i>=n then if found then Some(String.concat "" (List.rev acc)) else None
   else if i+m<=n && String.sub path i m=needle then
     replace (i+m) (replacement::acc) true
   else replace (i+1) (String.make 1 path.[i]::acc) found in
 replace 0 [] false

let paired_colored_model path =
 match replace_pt_variant path with
 | None->None
 | Some colored when Sys.file_exists colored ->
   let marker=Filename.concat (Filename.dirname path) "equiv_col" in
   if not(Sys.file_exists marker) then None else
   let channel=open_in_bin marker in
   let contents=Fun.protect ~finally:(fun()->close_in_noerr channel) (fun()->input_line channel |> String.trim) in
   if contents="TRUE" then Some colored else None
 | Some _->None
let sha=Hash.sha
exception Adaptive_error of Status.t * string * Yojson.Safe.t
let initial_floors net (config:Config.t) =
 Array.map(fun (place:Petri.place)->Z.max config.bound place.initial)net.Petri.places

let initial_onesafe_eligible (config:Config.t) =
 config.exam="OneSafe" && config.bounds="certified" && not config.diagnostics
 && (config.auto_strat || config.strategy<>"explicit")

let pt_initial_unsafe_place ~check net =
 Array.find_map(fun (place:Petri.place)->
   check();
   if Z.gt place.initial Z.one then Some(place.id,place.initial) else None)net.Petri.places

let initial_unsafe_kind="initial_unsafe_marking"
let initial_unsafe_proof (place,tokens) =
 `Assoc["kind",`String initial_unsafe_kind;"place",`String place;"tokens",`String(Z.to_string tokens)]

let initial_unsafe_choice config =
 `Assoc["reason",`String initial_unsafe_kind;"implementation",`String "initial_marking";
        "variables",`Null;"options",Config.to_json config]

let initial_unsafe_result ~start ~parsed ~check
    ~(progress : ?details:(string * Yojson.Safe.t) list -> string -> string option -> unit)
    (config:Config.t) witness =
 check();
 let proof=initial_unsafe_proof witness in
 let automatic=if config.auto_strat then begin
   let choice=initial_unsafe_choice config in
   let history=`List[choice] in
   Progress.write "auto-strategy-history.json" history;
   ["auto_strategy",choice;"auto_strategy_history",history]
 end else [] in
 progress ~details:(("proof",proof)::automatic) "properties" (Some initial_unsafe_kind);
 let finished=Unix.gettimeofday() in
 `Assoc(automatic @ [
   "implementation",`String "initial_marking";"states",`Null;"deadlocks",`Null;
   "nodes",`Null;"variables",`Null;"trace",`Null;"bound_history",`List[];
   "verdicts",`Assoc["OneSafe",`Bool false];"reachability_complete",`Bool false;"proof",proof;
   "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float 0.;"solve",`Float 0.;
     "properties",`Float(finished-.parsed);"count_exact",`Float 0.]])

let inspect_auto_strat ?native_unfolder ?properties ?(bound_history=[]) path config =
 Config.validate config;
 let started=Unix.gettimeofday() in
 let check()=if Unix.gettimeofday()-.started>config.Config.timeout then fail Timeout "strategy inspection timeout" in
 let auto={config with auto_strat=true} in
 let look_for_initial=bound_history=[] && initial_onesafe_eligible auto in
 let inspect_initial witness =
   check();
   `Assoc["status",`String "PREPARED";"auto_strategy_history",`List[initial_unsafe_choice auto];
          "proof",initial_unsafe_proof witness] in
 let inspect ?(original=true) ?properties ?generic_formula path =
   let net=Pnml.parse path in
   match if original && look_for_initial then pt_initial_unsafe_place ~check net else None with
   | Some witness->inspect_initial witness
   | None->
   let select floors =
     check();
     Auto_strategy.select ~check ?floor_bounds:floors ?properties ?generic_formula
       ?colored_model_path:(paired_colored_model path) net auto
     |> Auto_strategy.describe_selection ~net ?properties in
   let first=select None in
   let floors=initial_floors net config in
   let open Yojson.Safe.Util in
   let retries=List.map(fun retry->
     List.iter(fun update->
       let place=Petri.place_index net (member "place" update |> to_string) in
       let raised=member "raised_to" update |> to_string |> Z.of_string in
       if Z.lt raised floors.(place) then fail Invalid_input "invalid bound replay: decreasing floor";
       floors.(place)<-raised
     )(member "expanded" retry |> to_list);
     select(Some floors)
   )bound_history in
   `Assoc["status",`String "PREPARED";"auto_strategy_history",`List(first::retries)] in
 try inspect ?properties path with
 | Error(Unsupported,message) when String.starts_with ~prefix:"colored or unknown net type" message ->
   match if look_for_initial then Colored_input.initial_unsafe_place ~check path else None with
   | Some witness->inspect_initial witness
   | None->
   let slots=if bound_history=[] && Colored_solve.eligible auto then Colored_slots.compile ~check path else None in
   (match slots with
    | Some plan->
      let witnesses=auto.exam="ReachabilityCardinality" &&
        Option.fold ~none:false ~some:(fun path->
            Option.is_some(Colored_solve.cardinality_witnesses auto (Property.load path)))properties in
      `Assoc["status",`String "PREPARED";"auto_strategy_history",`List[Colored_solve.choice ~witnesses auto plan];
                       "proof",Colored_solve.certificate plan]
    | None->
      let direct=if bound_history=[] then Colored_input.direct ~check path auto else None in
      match direct with
      | Some plan->`Assoc["status",`String "PREPARED";"auto_strategy_history",`List[Colored_input.choice auto plan];
                         "proof",Colored_input.proof plan]
      | None->Import.with_pt ?native_unfolder path properties config (fun path properties generic_formula->inspect ~original:false ?properties ?generic_formula path))

module type Bdd = sig
 include Robdds.Intf.S with type var=int
 val and_exists_bounded : work:int -> VarsSet.t -> t -> t -> t option
 val count_exact_with_nodes : int list -> t -> string * int
end
let native_phase (before:Robdds.C68MT.statistics) (after:Robdds.C68MT.statistics) =
 let i64 n=`Intlit(Int64.to_string n) in
 let segments get stats=Array.fold_left(fun n segment->Int64.add n(get segment))0L stats.Robdds.C68MT.segments in
 let difference get=Int64.sub(get after)(get before) |> i64 in
 let caches=Array.to_list(Array.mapi(fun index name->
   let sum get stats=segments(fun (segment:Robdds.C68MT.segment_stats)->get segment.caches.(index))stats in
   name,`Assoc["hits",difference(sum(fun(c:Robdds.C68MT.cache_stats)->Int64.add c.hits_new c.hits_old));
    "misses",difference(sum(fun(c:Robdds.C68MT.cache_stats)->c.misses));
    "evictions",difference(sum(fun(c:Robdds.C68MT.cache_stats)->c.evictions))]) [|"and";"and_exists";"polarity_flip";"and_exists_flip"|]) in
 let contexts=Array.to_list(Array.mapi(fun i name->
   let context stats=stats.Robdds.C68MT.context_stats.(i) in
   let measure get=difference(fun stats->get (context stats)) in
   name,`Assoc["comparisons",measure(fun c->c.comparisons);
    "changes",measure(fun c->c.changes);"cleared_entries",measure(fun c->c.cleared_entries);
    "clear_ns",measure(fun c->c.clear_ns)]) [|"and_exists";"polarity_flip";"and_exists_flip"|]) in
 let work get stats=Array.fold_left(fun n (w:Robdds.C68MT.worker_stats)->Int64.add n(get w.activity.work))(get stats.Robdds.C68MT.caller_activity.work)stats.worker_stats in
 `Assoc["operations",difference(fun s->s.Robdds.C68MT.operations);
  "nodes_created",difference(segments(fun(s:Robdds.C68MT.segment_stats)->s.insertions));
  "live_nodes_start",i64 before.live_nodes;"live_nodes_end",i64 after.live_nodes;
  "collections",difference(fun s->s.Robdds.C68MT.collections);"gc_ns",difference(fun s->s.Robdds.C68MT.gc_ns);
  "caches",`Assoc caches;"cache_contexts",`Assoc contexts;"detailed_metrics_enabled",`Bool after.metrics_enabled;
  "internal_and_calls",(if after.metrics_enabled then difference(work(fun(w:Robdds.C68MT.work_stats)->w.and_calls)) else `Null);
  "internal_and_exists_calls",(if after.metrics_enabled then difference(work(fun(w:Robdds.C68MT.work_stats)->w.and_exists_calls)) else `Null)]
let run_pt ?properties ?generic_formula ?parse_step ?(start=Unix.gettimeofday()) path config =
 Config.validate config;
 let progress=Progress.create ~started:start () in
 progress "parse" parse_step;
 let check()=if Unix.gettimeofday()-.start > config.Config.timeout then fail Timeout "solver wall time exceeded" in
 let net=Pnml.parse path in check();
 let parsed=Unix.gettimeofday() in
 match if generic_formula=None && initial_onesafe_eligible config then pt_initial_unsafe_place ~check net else None with
 | Some witness->initial_unsafe_result ~start ~parsed ~check ~progress config witness
 | None->
 let bound_history=ref [] in
 let strategy_history=ref [] in
 let verified_fireability=Hashtbl.create 16 in
 let history_json ()=`List(List.rev !bound_history) in
 let strategy_history_json ()=`List(List.rev !strategy_history) in
 let persist=Progress.write in
 let persist_history ()=persist "bound-history.json" (history_json()) in
 let expand_bounds (config:Config.t) floors (witness:Bound.witness) =
   if config.bounds<>"certified" then fail Bound_exceeded "enabled firing leaves the encoded domain";
   if config.encoding="nupn" && config.strategy<>"explicit" then
     fail Unsupported "NUPN encoding cannot adapt token bounds";
   let next=Array.copy floors in
   let expanded=List.map(fun (violation:Bound.violation)->
     if violation.certified then fail Internal_error "certified place bound was exceeded";
     let doubled=Z.mul violation.previous (Z.of_int 2) in
     let target=Z.max violation.required (Z.max Z.one doubled) in
     if Z.leq target violation.previous then fail Internal_error "adaptive bound did not increase";
     next.(violation.place)<-Z.max next.(violation.place) target;
     `Assoc["place",`String net.places.(violation.place).id;
       "previous",`String(Z.to_string violation.previous);
       "witness",`String(Z.to_string violation.required);
       "raised_to",`String(Z.to_string target)])witness.violations in
   let record=`Assoc["round",`Int(List.length !bound_history+1);
     "transition",`String witness.transition;
     "outcome",`String "overflow_retry";
     "elapsed_seconds",`Float(max 0.(Unix.gettimeofday()-.start));
     "variables",(match witness.variables with None->`Null|Some n->`Int n);
     "expanded",`List expanded] in
   bound_history:=record::!bound_history;persist_history();
   next in
 let with_history result=match result with
  | `Assoc fields->
    let automatic=if config.auto_strat then ["auto_strategy_history",strategy_history_json()] else [] in
    `Assoc(fields @ ["bound_history",history_json()] @ automatic)
  | _->result in
 if config.strategy="explicit" && not config.auto_strat then begin
   if config.exam<>"StateSpace" && config.exam<>"ReachabilityDeadlock" then fail Unsupported "explicit strategy supports StateSpace and ReachabilityDeadlock";
   let rec attempt floors =
    check();
    let reduction=if config.bounds="certified" then Some(Reduction.analyze ~check ?floor_bounds:floors net config) else None in
    progress "solve" None;
    try
     let graph=Explicit.explore ~check ?bounds:(Option.map(fun r->(Reduction.bounds r))reduction)
       ?certified_bounds:(Option.map(fun r->(Reduction.certified r))reduction)
       ?on_bound_exceeded:(if config.bounds="certified" then Some(fun witness->raise(Bound.Overflow witness)) else None)
       ~bound:config.bound net in
     let deadlocks=Array.fold_left(fun n e->if e=[] then n+1 else n) 0 graph.edges in
     let trace=if config.exam="ReachabilityDeadlock" then
       let index=ref None in Array.iteri(fun i es->if es=[] && !index=None then index:=Some i)graph.edges;
       match !index with None->`Null | Some i->`Assoc["transitions",`List(List.map(fun id->`String id)(Explicit.trace graph i))]
       else `Null in
     let finished=Unix.gettimeofday() in
     `Assoc["trace",trace;"states",`String(string_of_int(Array.length graph.states));"deadlocks",`String(string_of_int deadlocks);
       "verdicts",`Assoc(if config.exam="ReachabilityDeadlock" then ["deadlock",`Bool(deadlocks>0)] else []);
       "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float 0.;"solve",`Float(finished-.parsed);"properties",`Float 0.;"count_exact",`Float 0.]]
    with Bound.Overflow witness->
     let next=expand_bounds config (Option.value ~default:(initial_floors net config) floors) witness in
     Gc.full_major();attempt(Some next)
   in
   (try with_history(attempt None) with
    | Status.Error(status,message) when !bound_history<>[] ->persist_history();raise(Adaptive_error(status,message,history_json()))
    | Out_of_memory when !bound_history<>[] ->persist_history();raise(Adaptive_error(Out_of_memory,"out of memory after adaptive bound expansion",history_json())))
 end else begin
   let stable_witnesses=lazy(
     if config.exam="StableMarking" && not config.diagnostics && config.bounds="certified" then
       Option.bind (Property.stable_marking_groups ~check net generic_formula)
         (Explicit.stable_marking_witnesses ~check net)
     else None) in
   let profile_events=if Sys.getenv_opt "MCC_PROFILE_EVENTS"=Some "1" then
     let checkpoint=Progress.create ~filename:"event-profile.json" ~started:start () in
     Some(fun step details->checkpoint ~details "prepare" (Some step))
     else None in
   let solve (config:Config.t) ~selection ~population
       ~(progress : ?details:(string * Yojson.Safe.t) list -> string -> string option -> unit) backend plan =
   let net=Option.fold ~none:net ~some:(fun p->p.Population.net)population in
   let proof_start=Unix.gettimeofday() in
   if config.exam="StableMarking" && not config.diagnostics && config.bounds="certified" then
     progress "properties" (Some "stable_marking_witnesses");
   let deadlock_proof=match plan with
     | Symbolic.Reduced(reduction,_,_) when config.exam="ReachabilityDeadlock"
          && Option.is_none population && not config.diagnostics && config.bounds="certified" ->
       progress "properties" (Some "certified_deadlock_cover");
       Deadlock_proof.prove ~check net reduction
     | _ -> None in
   match Lazy.force stable_witnesses,deadlock_proof,plan with
   | Some witnesses,_,_ ->
     check();
     let certificate=List.mapi(fun group path->
       `Assoc["group",`Int group;"transitions",`List(List.map (fun id->`String id) path)])witnesses in
     with_history (`Assoc(selection @ [
       "implementation",`Null;"states",`Null;"deadlocks",`Null;"nodes",`Null;
       "variables",`Int(Z.to_int(Symbolic.required_variables plan));
       "verdicts",`Assoc["StableMarking",`Bool false];"reachability_complete",`Bool false;
       "proof",`Assoc["kind",`String "stable_marking_witnesses";"witnesses",`List certificate];
       "trace",`Null;
       "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(proof_start-.parsed);
         "solve",`Float 0.;"properties",`Float(Unix.gettimeofday()-.proof_start);"count_exact",`Float 0.]]))
   | None,Some proof,Symbolic.Reduced(_,layout,stages) ->
     let finished=Unix.gettimeofday() in
     check();
     with_history (`Assoc(selection @ [
       "implementation",`Null;"states",`Null;"deadlocks",`String "0";"nodes",`Null;
       "verdicts",`Assoc["deadlock",`Bool false];"reachability_complete",`Bool false;
       "proof",Deadlock_proof.to_json net proof;"trace",`Null;
       "variables",`Int(Z.to_int layout.required);
       "state_variables",`Int(Z.to_int layout.state);
       "preparation",`Assoc(List.rev_map(fun (name,seconds)->name,`Float seconds)stages);
       "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(proof_start-.parsed);
         "solve",`Float 0.;"properties",`Float(finished-.proof_start);"count_exact",`Float 0.]]))
   | None,None,Symbolic.Reduced(reduction,layout,stages)
     when config.exam="OneSafe" && generic_formula=None && Option.is_none population && not config.diagnostics
          && Reduction.one_safe reduction ->
     progress "properties" (Some "certified_place_bounds");
     check();
     let details=Reduction.to_json ~required:layout.required
       ~capacity:(Config.variable_capacity backend) net reduction in
     check();
     let finished=Unix.gettimeofday() in
     with_history (`Assoc(selection @ [
       "implementation",`Null;"states",`Null;"deadlocks",`Null;"nodes",`Null;
       "verdicts",`Assoc["OneSafe",`Bool true];"reachability_complete",`Bool false;
       "proof",`Assoc["kind",`String "certified_place_bounds";
         "places",`Int(Array.length (Reduction.bounds reduction))];
       "trace",`Null;"variables",`Int(Z.to_int layout.required);
       "state_variables",`Int(Z.to_int layout.state);
       "preparation",`Assoc(List.rev_map(fun (name,seconds)->name,`Float seconds)stages);
       "reduction",details;"native_stats",`Null;"native_solve",`Null;"native_peak_bytes",`Null;
       "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(finished-.parsed);
         "solve",`Float 0.;"properties",`Float 0.;"count_exact",`Float 0.]]))
   | _ ->
   let prepare_progress step=progress "prepare" (Some step) in
   let native=backend=Config.C68mt in
   let check=if native then check else begin
     (* OCaml has no hard heap-size limit. Keep its collector responsive to
        the configured process budget, and fail before consuming the cgroup's
        final headroom if the live Table graph itself no longer fits. *)
     let budget=Config.memory_bytes config.memory in
     let words=budget/(Sys.word_size/8) in
     let control=Gc.get() in
     Gc.set {control with
       minor_heap_size=min (8*1024*1024/(Sys.word_size/8))
         (max control.minor_heap_size (words/4096));
       major_heap_increment=8*1024*1024;
       space_overhead=60;
       max_overhead=100};
     let next_collection=ref 0. in
     let table_check () =
       check();
       let now=Unix.gettimeofday() in
       if now>= !next_collection then begin
         next_collection:=now+.1.;
         let stats=Gc.quick_stat() in
         if stats.heap_words>=words-words/4 then begin
           Gc.full_major();
           let after=Gc.stat() in
           if after.heap_words>=words-words/4 then Gc.compact();
           let live=(Gc.stat()).live_words in
           if live>=words-words/10 then fail Out_of_memory
             (Printf.sprintf "Table live OCaml heap reached %.1f%% of the configured memory limit"
               (100. *. float live /. float words))
         end
       end
     in
     table_check
   end in
   let (module B : Bdd)=if native then begin
     if config.diagnostics then Unix.putenv "ROBDD_C68MT_METRICS" "1";
     let budget=match Sys.getenv_opt "MCC_C68MT_NATIVE_LIMIT" with
      | Some size->Config.memory_bytes size
      | None->Config.memory_bytes config.memory / 4 * 3 in
     Unix.putenv "ROBDD_C68MT_MEMORY_LIMIT" (string_of_int budget);
     let module Native=Robdds.C68MT.Make(struct let workers=config.workers let segments=64 end)(Symbolic.V) in
     (module Native)
   end else begin
     let module Table=Robdds.Table.Make(Symbolic.V) in
     (module struct
       include Table
       let and_exists_bounded ~work:_ _ _ _ = None
       let count_exact_with_nodes vars diagram=count_exact vars diagram,count_nodes diagram
     end)
   end in
   let module S=Symbolic.Make(B) in
   let module P=Property.Make(B) in
   let module Temporal=Ltl.Make(B) in
   let model=S.compile_prepared ~check ~progress:prepare_progress ?profile_events ~backend plan net config in check();
   let native_start=if native then Some(Robdds.C68MT.stats()) else None in
   let prepared=Unix.gettimeofday() in
   let reachability_properties=lazy(match properties with
     | None->fail Invalid_input "--properties is required"
     | Some path->let formulas=Property.load path in
       let formulas=match population with
         | None->formulas
         | Some quotient->(match Population.map_properties quotient formulas with
           | Some mapped->mapped
           | None->fail Internal_error "population quotient does not preserve fireability properties") in
       let validate=Property.validator net in
       List.iter(fun (p:Property.t)->validate p.formula)formulas;
       formulas) in
   let fireability_queries=lazy(
     let formulas=Lazy.force reachability_properties in
     let queries=List.filter_map(fun (p:Property.t)->
       Option.map(fun (goal,answer)->goal,(p.id,`Bool answer))
         (Property.fireability_witness p.formula))formulas in
     if List.length queries=List.length formulas then queries else []) in
   (* On layouts admitted by compression, stop when all verdicts have
      witnesses. Unresolved queries still use the ordinary fixed point. *)
   let witness_search=match S.reduction model with
     | Some reduction when not config.diagnostics && Z.gt (Reduction.before reduction) (Z.of_int 256)
       && Array.for_all Fun.id (Reduction.invariant_bounds reduction) ->
       (match config.exam,generic_formula with
       | "ReachabilityFireability",_ ->
         Some(List.split(Lazy.force fireability_queries))
       | "QuasiLiveness",None ->
         Some(Array.to_list(Array.map(fun (tr:Petri.transition)->Property.Fireable[tr.id])net.transitions),
              ["QuasiLiveness",`Bool true])
       | _->None)
     | _->None in
   let exception Witnessed of (string * Yojson.Safe.t) list * Yojson.Safe.t option in
   let on_states=match witness_search with
     | Some (goals,verdicts) when goals<>[] ->
       let remaining=ref goals in
       fun states->
         remaining:=List.filter(fun goal->check();B.equals B.f (P.evaluate ~check model states goal)) !remaining;
         if !remaining=[] then raise(Witnessed(verdicts,None))
     | _->fun _->() in
   let sample_fireability=match S.reduction model with
     | Some reduction when config.exam="ReachabilityFireability" && not config.diagnostics
         && config.bounds="certified"
         && List.mem config.strategy ["bfs-frontier";"bfs-reached";"chaining"]
         && Array.exists not (Reduction.invariant_bounds reduction) ->
       (match Lazy.force fireability_queries with
       | []->None
       | queries->
         let previous_round=ref 0 and next_sample=ref 0. in
         let rec holds marking = function
           | Property.Neg goal->not(holds marking goal)
           | Property.And goals->List.for_all (holds marking) goals
           | Property.Or goals->List.exists (holds marking) goals
           | atom->Property.atom net marking atom in
         Some(fun reached->
           let now=Unix.gettimeofday() and round=S.rounds model in
           if now>= !next_sample || (round<=4 && round<> !previous_round) then begin
             previous_round:=round;
             List.iter(fun (goal,_)->
               if not(Hashtbl.mem verified_fireability goal) then begin
                 check();
                 let target=P.evaluate ~check model reached goal in
                 match S.witness ~check ~allow_incomplete:true model ~reached ~target with
                 | None->()
                 | Some(transitions,markings)->
                   if not(holds (List.hd(List.rev markings)) goal) then
                     fail Internal_error "fireability witness does not satisfy its goal";
                   Hashtbl.add verified_fireability goal transitions
               end)queries;
             next_sample:=Unix.gettimeofday()+.5.;
             if List.for_all(fun (goal,_)->Hashtbl.mem verified_fireability goal)queries then begin
               let witnesses=List.map(fun (goal,(id,verdict))->
                 let transitions=Hashtbl.find verified_fireability goal in
                 `Assoc["id",`String id;"verdict",verdict;
                   "transitions",`List(List.map(fun id->`String id)transitions)])queries in
               let proof=`Assoc["kind",`String "verified_fireability_witnesses";"witnesses",`List witnesses] in
               raise(Witnessed(List.map snd queries,Some proof))
             end
           end))
     | _->None in
   let on_states=match sample_fireability with
     | Some sample when config.strategy="chaining"->sample
     | _->on_states in
   let relation_groups=if S.relation_partition_count model=0 then [] else
     ["relation_groups",`Int(S.relation_partition_count model)] in
   let fusion=["assignment_fusion",S.assignment_fusion_json model] in
   progress ~details:(fusion @ relation_groups) "solve" None;
   let image_cache_profile=
     if native && Sys.getenv_opt "MCC_PROFILE_IMAGE_CACHE"=Some "1" then begin
       let checkpoint=Progress.create ~filename:"image-cache-profile.json" ~started:start () in
       let relation=if config.relation="global" then begin
         checkpoint "solve" (Some "build_global_relation");
         let started=Unix.gettimeofday() in
         let relation=Lazy.force (S.global model) in
         let built=Unix.gettimeofday() in
         let details=["global_build_seconds",`Float(built-.started)] in
         checkpoint ~details "solve" (Some "count_global_nodes");
         let nodes=B.count_nodes relation in
         ("global_nodes",`Int nodes)::("global_count_seconds",`Float(Unix.gettimeofday()-.built))::details
       end else if S.relation_partition_count model=0 then relation_groups else
         let masks=S.relation_quantification_masks model |> List.sort_uniq compare in
         ("quantification_masks",`Int(List.length masks))::relation_groups in
       let before=Robdds.C68MT.stats() in
       let started=Unix.gettimeofday() in
       let next_sample=ref started in
       Some(fun ~force round->
         let now=Unix.gettimeofday() in
         if force || now >= !next_sample then begin
           next_sample:=now+.10.;
           let details=["round",`Int round;"symbolic_images",`Int (S.images model);
             "profiled_seconds",`Float(now-.started);
             "native",native_phase before (Robdds.C68MT.stats())] @ relation in
           checkpoint ~details "solve" None
         end)
     end else None in
   let sample_round round=round<=4 || round mod 16=0 in
   let on_round round=
     if sample_round round then
       progress ~details:(
         ["symbolic_images",`Int (S.images model);
          "symbolic_skipped_images",`Int (S.skipped_images model)] @ fusion @ relation_groups)
         "solve" (Some ("round "^string_of_int round));
     Option.iter(fun sample->sample ~force:false round)image_cache_profile in
   let profile=if Sys.getenv_opt "MCC_PROFILE_BFS"=Some "1" then
     let checkpoint=Progress.create ~filename:"bfs-profile.json" ~started:start () in
     Some(S.create_bfs_profile(fun details->
       let native_details=match native_start with
         | None->[]
         | Some before->["native",native_phase before (Robdds.C68MT.stats())] in
       let details=("round",`Int (S.rounds model))::("symbolic_images",`Int (S.images model))::
         ("symbolic_skipped_images",`Int (S.skipped_images model))::
         ("overflow_predicates",`Int (S.overflow_predicates model))::(details @ native_details) in
       checkpoint ~details "solve" None))
     else None in
   let profile_frontier=
     if native && Sys.getenv_opt "MCC_PROFILE_LIVE_ROOTS"=Some "1" then begin
       let next=ref 0. and samples=ref [] in
       let memory_file=try
         In_channel.with_open_text "/proc/self/cgroup" (fun ch->
           In_channel.input_lines ch |> List.find_map(fun line->
             if String.starts_with ~prefix:"0::/" line then
               Some("/sys/fs/cgroup"^String.sub line 3 (String.length line-3)^"/memory.current")
             else None))
         with Sys_error _->None in
       let i64 n=`Intlit(Int64.to_string n) in
       let early_gc=Sys.getenv_opt "MCC_C68MT_EARLY_GC"=Some "1" in
       let ocaml_gc=Sys.getenv_opt "MCC_C68MT_OCAML_GC"=Some "1" in
       let ocaml_threshold=Int64.of_int(Config.memory_bytes config.memory / 4) in
       let cgroup_bytes ()=match memory_file with
        | None->`Null
        | Some path->
          (try In_channel.with_open_text path (fun ch->
             i64(Int64.of_string(String.trim(In_channel.input_all ch))))
           with Sys_error _ | Failure _->`Null) in
       Some(fun reached frontier->
         let now=Unix.gettimeofday() in
         if now>= !next then begin
           next:=now+.30.;
           let stats=Robdds.C68MT.stats() in
           let memory=cgroup_bytes () in
           let count root=
             if Int64.mul stats.memory_bytes 5L >= Int64.mul stats.memory_limit 4L then `Null
             else try `Int(B.count_nodes root) with Out_of_memory->`Null in
           let reached_nodes=count reached and frontier_nodes=count frontier in
           let after=Robdds.C68MT.stats() in
           let collect_native=early_gc && Int64.mul after.memory_bytes 3L >= after.memory_limit in
           let collect_ocaml=ocaml_gc && after.memory_bytes>=ocaml_threshold in
           let collection=if collect_native || collect_ocaml then begin
             let started=Unix.gettimeofday() in
             let handles_before=Robdds.C_stats.live_handles() in
             Gc.full_major(); Gc.full_major();
             let handles_after=Robdds.C_stats.live_handles() in
             if collect_native then Robdds.C68MT.collect();
             let collected=Robdds.C68MT.stats() in
             `Assoc["seconds",`Float(Unix.gettimeofday()-.started);
               "forced_native",`Bool collect_native;
               "handles_before",`Int handles_before;"handles_after",`Int handles_after;
               "native_collections_after",i64 collected.collections;
               "native_nodes_before",i64 after.live_nodes;"native_nodes_after",i64 collected.live_nodes;
               "native_bytes_before",i64 after.memory_bytes;"native_bytes_after",i64 collected.memory_bytes;
               "cgroup_bytes_after",cgroup_bytes ()]
           end else `Null in
           let sample=`Assoc["round",`Int (S.rounds model);"elapsed_seconds",`Float(now-.start);
             "reached_nodes",reached_nodes;"frontier_nodes",frontier_nodes;
             "cgroup_bytes",memory;"native_bytes",i64 stats.memory_bytes;
             "native_limit",i64 stats.memory_limit;
             "native_nodes",i64 stats.live_nodes;"collections",i64 stats.collections;
             "collections_after_count",i64 after.collections;
             "forced_collection",collection;
             "sample_seconds",`Float(Unix.gettimeofday()-.now)] in
           samples:=sample::!samples;
           persist "bdd-roots-profile.json" (`List(List.rev !samples))
         end)
     end else None in
   let exception Deadlock_found of string list * Z.t array list in
   let on_frontier=
     if config.exam="ReachabilityDeadlock" && not config.diagnostics then
       Some(fun reached frontier->
         Option.iter(fun sample->sample reached frontier)profile_frontier;
         (* Limit the extra guard pass. The final check still covers all states. *)
         if sample_round (S.rounds model) then begin
           let target=S.deadlocks ~check model frontier in
           match S.witness ~check ~allow_incomplete:true model ~reached ~target with
           | None->()
           | Some(transitions,markings)->raise(Deadlock_found(transitions,markings))
         end)
     else match sample_fireability with
       | Some sample when config.strategy<>"chaining"->
         Some(fun reached frontier->
           Option.iter(fun profile->profile reached frontier)profile_frontier;
           sample reached)
       | _->profile_frontier in
   let and_exists_bounded=if native then Some B.and_exists_bounded else None in
   let backward_verdicts=match config.exam,S.reduction model with
     | ("ReachabilityCardinality"|"ReachabilityFireability"|"CTLCardinality"|"CTLFireability"),Some reduction
       when not config.diagnostics &&
         Array.for_all2 (||) (Reduction.certified reduction) (Reduction.invariant_bounds reduction) ->
       let strategies=ref [] in
       let verdicts=Lazy.force reachability_properties |> List.map(fun (property:Property.t)->
         match P.holds_initial_coi ~check model property.formula with
         | Some(answer,details)->strategies:=`Assoc["property",`String property.id;"coi",details]::!strategies;
           property.id,`Bool answer
         | None->strategies:=`Assoc["property",`String property.id;
             "strategy",`String "certified-domain-backward-fixpoint"]::!strategies;
           property.id,`Bool(P.holds_initial_from_domain ~check model property.formula)) in
       Some (verdicts,`List(List.rev !strategies))
     | _->None in
   let reached,early=match backward_verdicts with
   | Some (verdicts,strategies)->None,Some (`Verdicts(verdicts,Some(`Assoc[
       "kind",`String "property-directed-backward-fixpoints";
       "properties",`Int(List.length verdicts);"strategies",strategies])))
   | None->try
       Some(S.explore ~check ~on_round ~on_states ?on_frontier ?and_exists_bounded
         ~on_bound_exceeded:(fun witness->raise(Bound.Overflow witness)) ?profile model),None
     with
     | Witnessed(verdicts,proof)->None,Some (`Verdicts(verdicts,proof))
     | Deadlock_found(transitions,markings)->None,Some (`Deadlock(transitions,markings)) in
   let solved=Unix.gettimeofday() in
   Option.iter(fun p->S.sample_bfs_profile p solved)profile;
   Option.iter(fun sample->sample ~force:true (S.rounds model))image_cache_profile;
   let native_solve=match native_start with
     | Some before->native_phase before (Robdds.C68MT.stats())
     | None->`Null in
   let exploration=S.metrics_json model in
   let deadlock_states=lazy(S.deadlocks ~check model (Option.get reached)) in
   let ltl_diagnostics=ref `Null and trace=ref `Null and diagnostics_seconds=ref 0. in
   let deadlock_verdict get_witness =
     let started=Unix.gettimeofday() in
     let witness=get_witness() in
     trace:=(match witness with None->`Null | Some(transitions,markings)->
       let original,transitions,markings=match population with
         | None->net,transitions,markings
         | Some quotient->
           let transitions,markings=Population.lift ~check quotient transitions in
           quotient.original,transitions,markings in
       let final=List.hd(List.rev markings) in
       if Array.exists(fun event->check();Petri.enabled event final)original.transitions then
         fail Internal_error "deadlock witness has an enabled transition";
       `Assoc[
       "transitions",`List(List.map(fun id->`String id)transitions);
       "markings",`List(List.map(fun m->`List(Array.to_list(Array.map(fun n->`String(Z.to_string n))m)))markings)]);
     diagnostics_seconds:=Unix.gettimeofday()-.started;
     ["deadlock",`Bool(Option.is_some witness)] in
   progress "properties" None;
   let verdicts=match early with
   | Some (`Verdicts(verdicts,_))->verdicts
   | Some (`Deadlock witness)->deadlock_verdict (fun()->Some witness)
   | None->
     let reached=Option.get reached in
     match config.exam with
   | "StateSpace"->[]
   | "ReachabilityDeadlock"->
     deadlock_verdict (fun()->S.witness ~check model ~reached ~target:(Lazy.force deadlock_states))
   | "OneSafe" | "StableMarking" | "QuasiLiveness" | "Liveness" as exam->
     let verdict=match generic_formula with
     | Some formula->
       Property.validate net formula;
       P.holds_initial ~check model reached formula
     | None->match exam with
     | "OneSafe" -> Array.for_all Fun.id (Array.mapi(fun i (p:Petri.place)->
       if Option.fold ~none:false ~some:(fun q->q.Population.population_places.(i))population then true else
       let f=Property.AG(Property.Le(Property.Tokens[p.id],Property.Constant Z.one)) in
       P.holds_initial ~check model reached f) net.places)
     | "StableMarking" ->Array.exists(fun (p:Petri.place)->
       let c=Property.Tokens[p.id] and k=Property.Constant p.initial in
       let r=P.evaluate ~check model reached (Property.AG(Property.And[Property.Le(c,k);Property.Le(k,c)])) in
       not(B.equals B.f (B.(&&&) (S.initial model) r))) net.places
     | _ ->Array.for_all(fun (tr:Petri.transition)->
       let f=Property.EF(Property.Fireable[tr.id]) in
       let f=if exam="Liveness" then Property.AG f else f in
       P.holds_initial ~check model reached f) net.transitions in
     [exam,`Bool verdict]
   | "LTLCardinality" | "LTLFireability" ->
     let path=match properties with None->fail Invalid_input "--properties is required" | Some p->p in
     let ltl_progress step=progress "properties" (Some step) in
     let profile=if Sys.getenv_opt "MCC_PROFILE_LTL"=Some "1" then
       let checkpoint=Progress.create ~filename:"ltl-profile.json" ~started:start () in
       Some(fun details->checkpoint ~details "properties" (Some "ltl"))
       else None in
     let verdicts,diagnostics=Temporal.solve ~check ~progress:ltl_progress ?profile model reached path in
     ltl_diagnostics:=diagnostics;verdicts
   | "UpperBounds" ->
     let path=match properties with None->fail Invalid_input "--properties is required" | Some p->p in
     P.upper_bounds ~check model reached (Property.bounds path)
     |> List.map(fun (id,bound)->id,`String(Z.to_string bound))
   | "CTLCardinality" | "CTLFireability" | "ReachabilityCardinality" | "ReachabilityFireability" ->
     List.map(fun (p:Property.t)->
       p.id,`Bool(P.holds_initial ~check model reached p.formula)) (Lazy.force reachability_properties)
     | exam->fail Unsupported ("exam "^exam^"; verified conversion/product unavailable") in
   let verdicts=verdicts |> List.map Property_result.of_verdict |> Property_result.to_verdicts in
   let count_start=Unix.gettimeofday() in
   let weighted_count=Option.map(fun quotient->
     let module Count=Population.Count(B) in
     let coordinate place n=S.token_value model place (Z.of_int n) in
     Count.create ~check quotient ~coordinate
       ~count:(fun set->Z.of_string(B.count_exact (S.vars model) set))
   )population in
   let states,nodes,deadlocks,counting,counted=match reached with
     | None->`Null,`Null,`Null,`Null,count_start
     | Some reached->
       progress "count_exact"(Some "states_and_nodes");
       let states,nodes=match weighted_count with
         | None->B.count_exact_with_nodes (S.vars model) reached
         | Some count->Z.to_string(count reached),B.count_nodes reached in
       check();let states_counted=Unix.gettimeofday() in
       progress "count_exact"(Some "deadlock_set");
       let deadlock_set=Lazy.force deadlock_states in
       check();let deadlock_prepared=Unix.gettimeofday() in
       progress "count_exact"(Some "deadlocks");
       let deadlocks=match weighted_count with
         | None->B.count_exact (S.vars model) deadlock_set
         | Some count->Z.to_string(count deadlock_set) in
       check();let counted=Unix.gettimeofday() in
       `String states,`Int nodes,`String deadlocks,
       `Assoc["states_and_nodes",`Float(states_counted-.count_start);"deadlock_set",`Float(deadlock_prepared-.states_counted);"deadlocks",`Float(counted-.deadlock_prepared)],
       counted in
   progress "diagnostics" None;
   let node_seconds=0. in
   let i64 n=`Intlit(Int64.to_string n) in
   let native_stats,native_peak=
     if not native then `Null,`Null else
     let stats=Robdds.C68MT.stats() in
     `Assoc["memory_bytes",i64 stats.memory_bytes;"peak_bytes",i64 stats.peak_bytes;
       "memory_limit",i64 stats.memory_limit;"collections",i64 stats.collections;"gc_ns",i64 stats.gc_ns;
       "operations",i64 stats.operations;"live_nodes",i64 stats.live_nodes;"tasks",i64 stats.tasks;
       "helped_tasks",i64 stats.helped_tasks;"refused_reservations",i64 stats.refused_reservations;
       "workers",`List(Array.to_list(Array.map(fun (w:Robdds.C68MT.worker_stats)->`Assoc[
         "cpu_id",`Int w.cpu_id;"cpu_ns",i64 w.cpu_ns;"executed_tasks",i64 w.executed_tasks])stats.worker_stats))],
     i64 stats.peak_bytes in
   check();let finished=Unix.gettimeofday() in
   let proof=match early with Some (`Verdicts(_,Some proof))->["proof",proof] | _->[] in
   with_history (`Assoc(selection @ proof @ ["implementation",`String(Config.backend_name backend);"states",states;"deadlocks",deadlocks;"verdicts",`Assoc verdicts;
     "reachability_complete",`Bool(Option.is_some reached);
     "trace",!trace;
     "ltl",!ltl_diagnostics;
     "converter_lock_sha256",(if Sys.file_exists "data_mcc/converters.json" then `String(Hash.sha "data_mcc/converters.json") else `Null);
     "variables",`Int (S.required_variables model);"state_variables",`Int(List.length (S.vars model));
     "counting",counting;
     "preparation",`Assoc(List.map(fun(name,seconds)->name,`Float seconds)(S.preparation_timings model));
     "exploration",exploration;"symbolic_total",S.metrics_json model;
     "reduction",(match S.reduction model with None->`Null | Some r->
       Reduction.to_json ~required:(Z.of_int (S.required_variables model)) ~capacity:(Config.variable_capacity backend) net r);
     "nodes",nodes;
     "nodes_source",(if Option.is_some reached then `String(if native && Option.is_none population then "count_exact" else "count_nodes") else `Null);
     "native_stats",native_stats;"native_solve",native_solve;
     "native_peak_bytes",native_peak;
     "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(prepared-.parsed);"solve",`Float(max 0.(solved-.prepared-.(S.node_seconds model)));"properties",`Float(max 0. (count_start-.solved-. !diagnostics_seconds));"diagnostics",`Float(!diagnostics_seconds+.(S.node_seconds model)+.finished-.counted);"count_exact",`Float(counted-.count_start);"count_nodes",`Float node_seconds]]))
   in
   let rec attempt ?(allow_population=true) floors =
     progress "prepare" None;
     let prepare_progress step=progress "prepare" (Some step) in
     if config.auto_strat then prepare_progress "auto_strategy";
     let selected=Auto_strategy.select ~check ~progress:prepare_progress ?floor_bounds:floors
       ?properties ?generic_formula ?colored_model_path:(paired_colored_model path)
       ~allow_population net config in
     let selected_variables=match selected with
       | Auto_strategy.Symbolic_plan(_,plan,_) | Auto_strategy.Symmetric_plan(_,plan,_,_,_,_)->
         Symbolic.required_variables plan
       | _->Z.zero in
     if Z.gt selected_variables (Z.of_int 10_000) then failwith "too many variables";
     let selection=if config.auto_strat then begin
         let choice=Auto_strategy.describe_selection ~net ?properties selected in
         strategy_history:=choice::!strategy_history;
         persist "auto-strategy-history.json" (strategy_history_json());
         ["auto_strategy",choice]
       end else [] in
     let live_variables=if Z.sign selected_variables>0 then
       ["variables",`Int(Z.to_int selected_variables)] else [] in
     let report ?(details=[]) phase step=progress ~details:(selection @ live_variables @ details) phase step in
     if config.auto_strat then report "prepare" (Some "strategy_selected");
     match selected with
     | Auto_strategy.Marked_graph(_,certificate) ->
       let started=Unix.gettimeofday() in
       let proof=Marked_graph_liveness.to_json net certificate in
       report ~details:["proof",proof] "properties" (Some "marked_graph_liveness");
       check();
       with_history (`Assoc(selection @ [
         "implementation",`String "marked_graph";"states",`Null;"deadlocks",`Null;
         "verdicts",`Assoc[config.exam,`Bool(Marked_graph_liveness.verdict certificate)];
         "reachability_complete",`Bool false;"proof",proof;
         "trace",`Null;"nodes",`Null;"variables",`Int 0;"state_variables",`Int 0;
         "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(started-.parsed);
           "solve",`Float 0.;"properties",`Float(Unix.gettimeofday()-.started);"count_exact",`Float 0.]]))
     | Auto_strategy.Combinatorial(_,ring) ->
       let counting=Unix.gettimeofday() in
       report "count_exact" (Some "paired_transfer_ring");
       let states,deadlocks=Paired_transfer_ring.count ~check ring in
       check();
       with_history (`Assoc(selection @ [
         "implementation",`String "combinatorial";"states",`String(Z.to_string states);
         "deadlocks",`String(Z.to_string deadlocks);"verdicts",`Assoc[];
         "reachability_complete",`Bool true;"proof",Paired_transfer_ring.proof ring;
         "trace",`Null;"nodes",`Null;"variables",`Null;
         "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(counting-.parsed);
           "solve",`Float 0.;"properties",`Float 0.;"count_exact",`Float(Unix.gettimeofday()-.counting)]]))
     | (Auto_strategy.Symbolic_plan(profile,plan,_)
       | Auto_strategy.Symmetric_plan(profile,plan,_,_,_,_)) ->
       let population=match selected with
         | Auto_strategy.Symmetric_plan(_,_,_,_,_,population)->population
         | _->None in
       let backend=Config.backend (Symbolic.required_variables plan) in
       try solve profile ~selection ~progress:report ~population backend plan with
       | Bound.Overflow _ when Option.is_some population->
         Gc.full_major();Robdds.C68MT.collect();
         attempt ~allow_population:false floors
       | Bound.Overflow witness->
         let next=expand_bounds profile (Option.value ~default:(initial_floors net config) floors) witness in
         Gc.full_major();Gc.full_major();
         if backend=Config.C68mt then Robdds.C68MT.collect();
         attempt(Some next)
   in
   (try attempt None with
    | Status.Error(status,message) when !bound_history<>[] ->persist_history();raise(Adaptive_error(status,message,history_json()))
    | Out_of_memory when !bound_history<>[] ->persist_history();raise(Adaptive_error(Out_of_memory,"out of memory after adaptive bound expansion",history_json())))
 end

let run ?native_unfolder ?properties path config =
 let start=Unix.gettimeofday() in
 let paired_colored =
   if config.Config.auto_strat &&
      List.mem config.Config.exam ["ReachabilityFireability";"CTLFireability"] then
     match paired_colored_model path,properties with
     | Some model,Some properties->
       Option.bind (replace_pt_variant properties) (fun properties->
         if Sys.file_exists properties then Some(model,properties) else None)
     | _->None
   else None in
 match paired_colored with
 | Some(model,colored_properties)->
   let check()=if Unix.gettimeofday()-.start>config.Config.timeout then fail Timeout "solver wall time exceeded" in
   let colored_fallback ()=
     let progress=Progress.create ~started:start () in
     progress "parse" (Some "paired_colored_model");
     check();
     let parsed=Unix.gettimeofday() in
     progress "prepare" (Some "colored_slot_projection");
     match Colored_slots.compile ~check model with
     | Some plan->Colored_solve.run ~start ~parsed ~check ~properties:colored_properties config plan
     | None->run_pt ?properties ~start path config in
   (try run_pt ?properties ~start path config with
    | Failure message when message="too many variables" -> colored_fallback ())
 | None->
 try run_pt ?properties ~start path config with
 | Error(Unsupported,message) when String.starts_with ~prefix:"colored or unknown net type" message ->
   let parsed=Unix.gettimeofday() in
   let check ()=if Unix.gettimeofday()-.start>config.Config.timeout then fail Timeout "solver wall time exceeded" in
   match if initial_onesafe_eligible config then Colored_input.initial_unsafe_place ~check path else None with
   | Some witness->
     let parsed=Unix.gettimeofday() in
     let progress=Progress.create ~started:start () in
     initial_unsafe_result ~start ~parsed ~check ~progress config witness
   | None->
   let slots=if config.auto_strat && Colored_solve.eligible config then begin
       let progress=Progress.create ~started:start () in
       progress "prepare" (Some "colored_slot_projection");
       Colored_slots.compile ~check path
     end else None in
   match slots with
   | Some plan->Colored_solve.run ~start ~parsed ~check ?properties config plan
   | None->
     match Colored_input.direct ~check path config with
     | Some plan->Colored_input.run_direct ~start ~check config plan
     | None->Import.with_pt ?native_unfolder path properties config (fun path properties generic_formula->
         run_pt ?properties ?generic_formula ~parse_step:"converted_pnml" ~start path config)
