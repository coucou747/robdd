open Status
open Solver_common
open Solver_components

let solve_remaining ~certified_bounds ~certified_predicates ~check ~component_deadlock ~(config:Config.t)
  ~cooperative_ctl:_ ~early_enabled ~early_ltl ~generic_formula ~grid_details ~grid_group ~local ~net ~paired_model
  ~parsed ~prefiltered_ids ~(progress:?details:(string * Yojson.Safe.t) list -> string -> string option -> unit)
  ~record_state_space_witness ~request_plan ~run_component ~start ~state_space_evidence ~state_space_metrics ~sum_cap
  properties =
 let bound_history=ref [] in
 let state_space_proofs=Hashtbl.create 2 in
 List.iter(fun (key,value)->Hashtbl.replace state_space_proofs key value)state_space_metrics;
 let state_space_probe_done=ref (Hashtbl.mem state_space_proofs "max_token_in_place" &&
   Hashtbl.mem state_space_proofs "max_token_per_marking") in
 let state_space_witnesses=ref state_space_evidence in
 let working_bounds=ref certified_bounds and working_sum_cap=ref sum_cap in
 let strategy_history=ref [] in
 let coverability_result=ref None in
 let growing_cycle_certified=ref false in
 let coverability_verdicts=Hashtbl.create 16 in
 let multispace_report=ref None in
 let verified_fireability=Hashtbl.create 16 in
 let history_json ()=`List(List.rev !bound_history) in
 let strategy_history_json ()=`List(List.rev !strategy_history) in
 let persist=Progress.write in
 let persist_history ()=persist "bound-history.json" (history_json()) in
 let bound_local_families=ref [] in
 let bound_orbits=lazy(
   if config.auto_strat then begin
     let deadline=Unix.gettimeofday()+.min 5. (config.timeout*.0.02) in
     Some(Grid_symmetry.certified_place_orbits ~check ~deadline ?group:grid_group
       ~local_families:!bound_local_families net)
   end else None) in
 let expand_bounds (config:Config.t) floors (witness:Bound.witness) =
   if config.bounds<>"certified" then fail Bound_exceeded "enabled firing leaves the encoded domain";
   if config.encoding="nupn" && config.strategy<>"explicit" then
     fail Unsupported "NUPN encoding cannot adapt token bounds";
   let orbit place=match Lazy.force bound_orbits with None->[place] | Some members->members.(place) in
   let next,propagated=Bound.expand_floors ~check ~orbit floors witness.violations in
   let expanded=List.map(fun (violation:Bound.violation)->
     `Assoc["place",`String net.places.(violation.place).id;
       "previous",`String(Z.to_string violation.previous);
       "witness",`String(Z.to_string violation.required);
       "raised_to",`String(Z.to_string next.(violation.place))])witness.violations in
   let expanded=expanded @ List.map(fun (place,source)->
     `Assoc["place",`String net.places.(place).id;
       "previous_floor",`String(Z.to_string floors.(place));
       "symmetry_source",`String net.places.(source).id;
       "raised_to",`String(Z.to_string next.(place))])propagated in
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
    let request_plan=match request_plan with
      | None->[]
      | Some(`Assoc summary,_) when
          List.mem (List.assoc_opt "implementation" fields)
            [Some(`String "multispace");Some(`String "interface_mdd")]->
        ["request_plan",`Assoc(("execution",List.assoc "implementation" fields)::List.remove_assoc "execution" summary)]
      | Some(summary,_)->["request_plan",summary] in
    let multispace=match !multispace_report with None->[] | Some info->["multispace",info] in
    `Assoc(fields @ ["bound_history",history_json()] @ automatic @ request_plan @ multispace @ grid_details)
  | _->result in
 let coverability ()=match !coverability_result with
  | Some result->result
  | None->let result=Coverability.analyze ~check net in coverability_result:=Some result;result in
 let coverability_json result=
   let unbounded=Array.to_list(Array.mapi(fun i maximum->
     match maximum with None->Some(`String net.places.(i).id)|Some _->None)result.Coverability.maxima)
     |>List.filter_map Fun.id in
   `Assoc["nodes",`Int result.expanded;"unbounded_places",`List unbounded] in
 let answer_unbounded_state_space result=
   let started=Unix.gettimeofday() in
   with_history(`Assoc["implementation",`String "coverability_tree";
     "states",`Null;"transitions",`Null;"max_token_per_marking",`Null;"max_token_in_place",`Null;
     "state_space_finite",`Bool false;"coverability",coverability_json result;
     "verdicts",`Assoc[];"reachability_complete",`Bool true;"trace",`Null;"nodes",`Null;
     "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(started-.parsed);
       "solve",`Float(Unix.gettimeofday()-.started);"count_exact",`Float 0.]]) in
 let answer_coverable_exam result =
   let started=Unix.gettimeofday() in
   let verdicts=match config.exam with
    | "OneSafe" ->
      let safe=Array.for_all(function Some value->Z.leq value Z.one|None->false)result.Coverability.maxima in
      ["OneSafe",`Bool safe]
    | "QuasiLiveness" ->
      let live=Array.for_all Fun.id result.Coverability.fireable in
      ["QuasiLiveness",`Bool live]
    | _->[] in
   List.iter Progress.verdict verdicts;
   with_history(`Assoc["implementation",`String "coverability_tree";
     "states",`Null;"verdicts",`Assoc verdicts;"coverability",coverability_json result;
     "reachability_complete",`Bool true;"trace",`Null;"nodes",`Null;
     "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(started-.parsed);
       "solve",`Float(Unix.gettimeofday()-.started);"count_exact",`Float 0.]]) in
 let answer_coverable_bounds result =
   let started=Unix.gettimeofday() in
   let queries=Option.fold ~none:[] ~some:Property.bounds properties in
   let finite=ref [] and unbounded=ref [] in
   List.iter(fun (id,places)->
     let indices=List.map(Petri.place_index net)places in
     match Coverability.maximum_sum result indices with
     | Some value->let value=`String(Z.to_string value) in finite:=(id,value)::!finite;Progress.verdict(id,value)
     | None->unbounded:=id::!unbounded)queries;
   with_history(`Assoc["implementation",`String "coverability_tree";
     "states",`Null;"verdicts",`Assoc(List.rev !finite);
     "unbounded_bounds",`List(List.rev_map(fun id->`String id)!unbounded);
     "coverability",coverability_json result;"reachability_complete",`Bool true;
     "trace",`Null;"nodes",`Null;
     "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(started-.parsed);
       "solve",`Float(Unix.gettimeofday()-.started);"count_exact",`Float 0.]]) in
 let answer_coverable_reachability result =
   let supported=ref [] and unresolved=ref [] in
   let enabled marking (transition:Petri.transition) =
     List.for_all(fun(place,needed)->match marking.(place) with
       | None->true|Some value->Z.geq value needed)transition.pre in
   let rec predicate marking = function
     | Property.True->Some true
     | Property.False->Some false
     | Property.Fireable ids->Some(List.exists(fun id->enabled marking (Petri.transition net id))ids)
     | Property.Le(Property.Constant threshold,Property.Tokens places)->
       if Z.sign threshold<=0 then Some true else
       let sum=List.fold_left(fun total id->match marking.(Petri.place_index net id) with
         | None->threshold
         | Some value->Z.add total value)Z.zero places in
       Some(Z.geq sum threshold)
     | Property.And formulas->
       let values=List.map(predicate marking)formulas in
       if List.for_all Option.is_some values then Some(List.for_all Option.get values) else None
     | Property.Or formulas->
       let values=List.map(predicate marking)formulas in
       if List.for_all Option.is_some values then Some(List.exists Option.get values) else None
     | _->None in
   Option.iter(fun path->
     Property.load path |> List.iter(fun (property:Property.t)->
       match Early_proofs.target property.formula with
       | Some(target,answer,false)
         when List.for_all(fun marking->Option.is_some(predicate marking target))result.Coverability.markings ->
         let value=List.exists(fun marking->predicate marking target=Some true)result.markings in
         supported:=(property.id,`Bool (if value then answer else not answer))::!supported
       | _->unresolved:=property.id::!unresolved))properties;
   List.iter(fun (id,value)->
     Hashtbl.replace coverability_verdicts id value;
     Progress.verdict(id,value)) !supported;
   if !unresolved=[] && !supported<>[] then begin
     let started=Unix.gettimeofday() in
     Some(with_history(`Assoc["implementation",`String "coverability_tree";"states",`Null;
       "verdicts",`Assoc(List.rev !supported);"coverability",coverability_json result;
       "reachability_complete",`Bool true;"trace",`Null;"nodes",`Null;
       "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(started-.parsed);
         "solve",`Float(Unix.gettimeofday()-.started);"count_exact",`Float 0.]]))
   end else None in
 let coverability_action floors =
   if List.length !bound_history<2 ||
      not(List.mem config.exam ["StateSpace";"UpperBounds";"OneSafe";"QuasiLiveness";
        "ReachabilityCardinality";"ReachabilityFireability"])
   then None
   else
     let result=coverability() in
     match config.exam with
     | "StateSpace" when Array.exists Option.is_none result.Coverability.maxima ->
       Some(`Result(answer_unbounded_state_space result))
     | "StateSpace" ->
       let exact=Array.map Option.get result.Coverability.maxima in
       Some(`Retry(Array.mapi(fun i value->Z.max value floors.(i))exact))
     | "UpperBounds"->Some(`Result(answer_coverable_bounds result))
     | "OneSafe"|"QuasiLiveness"->Some(`Result(answer_coverable_exam result))
     | "ReachabilityCardinality"|"ReachabilityFireability"->
       Option.map(fun answer->`Result answer)(answer_coverable_reachability result)
     | _->None in
 let report_multispace info =
   multispace_report:=Some info;
   Progress.write "multispace.json" info in
 let multispace_fallback reason =
   if config.exam="StateSpace" && config.multispace<>"off" then
     report_multispace (`Assoc["enabled",`Bool false;"reason",`String reason]) in
 let independent_result=match request_plan,local with
  | _,Some {remaining=[];verdicts;component_count;profiles;_}->
    Some(`Assoc["implementation",`String "independent_components";
      "states",`Null;"deadlocks",`Null;"verdicts",`Assoc verdicts;"reachability_complete",`Bool false;
      "variables",`Int 0;"nodes",`Null;"components",`Int component_count;
      "counting",`Null;"native_stats",`Null;"native_peak_bytes",`Null;"component_profiles",`List profiles])
  | Some(_,Some product),_ when component_deadlock ->
    solve_independent_deadlock ~check ~run_component config net product
  | Some(_,Some product),_ when config.exam="StateSpace" && not config.diagnostics
      && config.strategy<>"explicit" && config.multispace<>"force" ->
    solve_independent_state_space ~check ~run_component config product
  | Some(_,Some product),_ when config.exam="UpperBounds" && not config.diagnostics ->
    Option.bind properties (solve_independent_upper_bounds ~check ~run_component config product)
  | _->None in
 match independent_result with
 | Some result->multispace_fallback "independent_components_selected";with_history result
 | None->
 if config.strategy="explicit" && not config.auto_strat then begin
   multispace_fallback "explicit_strategy_selected";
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
     let deadlocked=config.exam="ReachabilityDeadlock" && Array.exists(fun e->e=[])graph.edges in
     let trace=if config.exam="ReachabilityDeadlock" then
       let index=ref None in Array.iteri(fun i es->if es=[] && !index=None then index:=Some i)graph.edges;
       match !index with None->`Null | Some i->`Assoc["transitions",`List(List.map(fun id->`String id)(Explicit.trace graph i))]
       else `Null in
     let finished=Unix.gettimeofday() in
     let state_space_fields=if config.exam="StateSpace" then begin
       let transitions=Array.fold_left(fun total edges->Z.add total(Z.of_int(List.length edges)))Z.zero graph.edges in
       let max_per_marking=Array.fold_left(fun maximum marking->
         max maximum (Array.fold_left Z.add Z.zero marking))Z.zero graph.states in
       let max_in_place=Array.fold_left(fun maximum marking->
         Array.fold_left Z.max maximum marking)Z.zero graph.states in
       ["transitions",`String(Z.to_string transitions);
        "max_token_per_marking",`String(Z.to_string max_per_marking);
        "max_token_in_place",`String(Z.to_string max_in_place)]
     end else [] in
     let states=if config.exam="StateSpace" || config.diagnostics then `String(string_of_int(Array.length graph.states)) else `Null in
     List.iter(fun (key,value)->Progress.exact_metric key value)(
       if config.exam="StateSpace" then ("states",states)::state_space_fields else []);
     let deadlocks=if config.diagnostics then
       `String(string_of_int(Array.fold_left(fun n edges->if edges=[] then n+1 else n)0 graph.edges))
       else `Null in
     `Assoc(["implementation",`String "explicit";"reachability_complete",`Bool true;
       "trace",trace;"states",states;"deadlocks",deadlocks] @ state_space_fields @
       ["verdicts",`Assoc(if config.exam="ReachabilityDeadlock" then ["deadlock",`Bool deadlocked] else []);
       "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float 0.;"solve",`Float(finished-.parsed);"properties",`Float 0.;"count_exact",`Float 0.]] )
    with Bound.Overflow witness->
     let floors=Option.value ~default:(initial_floors net config) floors in
     (match coverability_action floors with
      | Some(`Result result)->result
      | Some(`Retry next)->Gc.full_major();attempt(Some next)
      | None->let next=expand_bounds config floors witness in Gc.full_major();attempt(Some next))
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
   let profile_events=if Sys.getenv_opt "MCC_PROFILE_EVENTS"=Some "1" || config.profile_robdd_ops then
     let checkpoint=Progress.create ~filename:"event-profile.json" ~started:start () in
     Some(fun step details->checkpoint ~details "prepare" (Some step))
     else None in
   (* Keep the Table manager and the reachable root alive across adaptive
      retries. Other roots, images and caches remain local to each attempt. *)
   let module Retry_table=Robdds.Table.Make(Symbolic.V) in
   let table_checkpoint=ref None in
   let previous_reservation=ref None in
   let module Backend = Solver_backend.Make(Retry_table) in
   let solve = Backend.solve ~auto_strategy_requested:config.auto_strat ~certified_predicates ~check ~coverability_verdicts ~early_enabled ~early_ltl ~generic_formula ~net ~parsed ~persist ~profile_events ~properties ~report_multispace ~stable_witnesses ~start ~state_space_proofs ~sum_cap ~table_checkpoint ~verified_fireability ~with_history
   in
   let rec attempt ?(allow_population=true) floors =
     progress "prepare" None;
     let prepare_progress step=progress "prepare" (Some step) in
     if config.auto_strat then prepare_progress "auto_strategy";
     let select ()=
       let certified_sums=Option.to_list(Option.map(fun limit->Marking_facts.{
         terms=List.init(Array.length net.Petri.places)(fun p->p,Z.one);limit;exact=false})!working_sum_cap) in
       Auto_strategy.select ~check ~progress:prepare_progress ?floor_bounds:floors
         ~certified_bounds:!working_bounds ~certified_sums
         ?pending_properties:(Option.map List.length prefiltered_ids)
         ?pending_ids:prefiltered_ids
         ?properties ?generic_formula ?colored_model_path:paired_model
         ~allow_population net config in
     let selected=select() in
     (* Give the inexpensive extrema proofs a chance before allocating a
        ROBDD. A newly certified tighter domain triggers a single new
        preparation, with all facts confined to this solver invocation. *)
     let selected=match selected with
       | (Auto_strategy.Symbolic_plan(_,Symbolic.Reduced(reduction,_,_),_)
         | Auto_strategy.Symmetric_plan(_,Symbolic.Reduced(reduction,_,_),_,_,_,None))
         when early_enabled && config.exam="StateSpace" && not !state_space_probe_done->
         state_space_probe_done:=true;
         let changed=ref false in
         let limit=if Reduction.completed_invariants reduction>0 then 20. else 2. in
         let timeout=min limit (max 0. (start+.config.timeout-.Unix.gettimeofday())*.0.03) in
         let deadline=Unix.gettimeofday()+.timeout in
         let exception Probe_expired in
         let check_probe ()=check();if Unix.gettimeofday()>=deadline then raise Probe_expired in
         let on_result id value path=
           Hashtbl.replace state_space_proofs id value;
           Progress.exact_metric id (`String(Z.to_string value));
           record_state_space_witness net state_space_witnesses id value path;
           if id="max_token_in_place" && Array.exists(fun bound->Z.gt bound value)(Reduction.bounds reduction) then begin
             working_bounds:=Array.to_list(Array.map(fun(p:Petri.place)->p.id,value)net.places)@ !working_bounds;
             changed:=true
           end;
           if id="max_token_per_marking" && Option.fold ~none:true ~some:(fun old->Z.gt old value)!working_sum_cap then begin
             working_sum_cap:=Some value;changed:=true
           end in
         progress "properties" (Some "certified_state_space_extrema");
         (try ignore(Explicit.state_space_witnesses ~check:check_probe ~timeout ~on_result net reduction)
          with Probe_expired->());
         if !changed then begin progress "prepare" (Some "state_space_proof_refinement");select() end else selected
       | _->selected in
     let selected=if config.auto_strat then
       reserve_restart_selection ~check ?previous:!previous_reservation selected
       else selected in
     let selected,preserved_order=match Backend.checkpoint_schema() with
       | None->selected,false
       | Some schema->align_restart_selection ~check schema selected in
     if preserved_order then begin
       (match !bound_history with
        | `Assoc fields::rest->
          bound_history:=`Assoc(("resume_order_preserved",`Bool true)::List.remove_assoc "resume_order_preserved" fields)::rest
        | _->());
       persist_history()
     end;
     previous_reservation:=selection_restart_schema selected;
     (match selected with
      | Auto_strategy.Symmetric_plan(_,_,_,_,symmetry,_)->
        bound_local_families:=List.filter(fun family->family.Symmetry.local)symmetry.families
      | _->());
     let selected_variables=match selected with
       | Auto_strategy.Symbolic_plan(_,plan,_) | Auto_strategy.Symmetric_plan(_,plan,_,_,_,_)->
         Symbolic.required_variables plan
       | _->Z.zero in
     let selection=if config.auto_strat then begin
         let choice=Auto_strategy.describe_selection ~net ?properties selected in
         strategy_history:=choice::!strategy_history;
         persist "auto-strategy-history.json" (strategy_history_json());
         ["auto_strategy",choice]
       end else [] in
     let live_variables=if Z.sign selected_variables>0 && Z.fits_int selected_variables then
       ["variables",`Int(Z.to_int selected_variables)] else [] in
     let report ?(details=[]) phase step=
       progress ~details:(selection @ live_variables @ grid_details @ details) phase step in
     if config.auto_strat then report "prepare" (Some "strategy_selected");
     match selected with
     | Auto_strategy.Symmetric_plan(_,_,_,_,_,Some population)
       when config.exam="StateSpace" && not population.Population.countable ->
       attempt ~allow_population:false floors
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
       multispace_fallback "combinatorial_strategy_selected";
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
       let global_backend=lazy(Config.backend (Symbolic.required_variables plan)) in
       let global () =
           (* Interface_space currently returns only states and deadlocks, so it
              cannot provide the complete MCC StateSpace tuple.  Do not spend
              time discovering a partition that must be discarded. *)
           let interface = None in
           match interface with
           | Some interface when config.exam<>"StateSpace" &&
               (Z.gt selected_variables Config.symbolic_variable_limit ||
                Interface_space.profitable interface)->
             let layout=Interface_space.diagnostics interface in
             let prepared=Unix.gettimeofday() in
             let fallback_json=Option.fold ~none:`Null ~some:(fun step->`String step) in
             let interface_progress (checkpoint:Interface_space.checkpoint) =
               progress ~details:(live_variables @ grid_details @ ["interface",`Assoc(layout @
                 ["round",`Int checkpoint.round;"phase",`String checkpoint.phase;
                  "peak_interned_nodes",`Int checkpoint.peak_interned_nodes;
                  "nodes_allocated",`Int checkpoint.nodes_allocated;
                  "frontier_interface_markings",`Int checkpoint.frontier_interface_markings;
                  "interned_values",`Int checkpoint.interned_values;
                  "reused_interface_slices",`Int checkpoint.reused_interface_slices;
                  "canonicalized_interface_outputs",`Int checkpoint.canonicalized_interface_outputs;
                  "skipped_symmetric_outputs",`Int checkpoint.skipped_symmetric_outputs;
                  "histogram_classes",`List(List.map (fun size->`Int size) checkpoint.histogram_classes);
                  "encoding_trials",`List checkpoint.encoding_trials;
                  "local_closures",`List checkpoint.local_closures;
                  "action_profiles_built",`Int checkpoint.action_profiles_built;
                  "action_profiles_reused",`Int checkpoint.action_profiles_reused;
                  "saturation_fallback",fallback_json checkpoint.saturation_fallback])])
                 "solve" (Some "interface_decision_diagram") in
             let result=Interface_space.solve ~check ~memory:(Config.memory_bytes config.memory)
               ~encoding:(if Interface_space.prefer_histograms interface then Histograms else Auto)
               ~progress:interface_progress interface in
             with_history (`Assoc(selection @ [
               "implementation",`String "interface_mdd";
               "states",`String(Z.to_string result.states);"deadlocks",`String(Z.to_string result.deadlocks);
               "verdicts",`Assoc[];"reachability_complete",`Bool true;"trace",`Null;
               "variables",`Null;"nodes",`Int result.nodes;
               "interface",`Assoc(layout @ ["rounds",`Int result.rounds;"peak_interned_nodes",`Int result.peak_interned_nodes;
                 "reused_interface_slices",`Int result.reused_interface_slices;
                 "canonicalized_interface_outputs",`Int result.canonicalized_interface_outputs;
                 "skipped_symmetric_outputs",`Int result.skipped_symmetric_outputs;
                 "histogram_classes",`List(List.map (fun size->`Int size) result.histogram_classes);
                 "encoding_trials",`List result.encoding_trials;
                 "local_closures",`List result.local_closures;
                 "action_profiles_built",`Int result.action_profiles_built;
                 "action_profiles_reused",`Int result.action_profiles_reused;
                 "saturation_fallback",fallback_json result.saturation_fallback]);
               "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(prepared-.parsed);
                 "solve",`Float(Unix.gettimeofday()-.prepared)]]))
           | _->solve profile ~selection ~progress:report ~population (Lazy.force global_backend) plan in
       let run () =
         if config.exam<>"StateSpace" || config.multispace="off" then global ()
         else if Option.is_some population || Option.is_some generic_formula then begin
           multispace_fallback "requires_original_pt_markings";
           global ()
         end else begin
           report "prepare" (Some "multispace_certification");
           match Multispace.prepare ~check net {profile with multispace=config.multispace} plan with
           | Error info->
             let families=match selected with
               | Auto_strategy.Symmetric_plan(_,_,_,_,symmetry,_)->symmetry.families
               | _->[] in
             (* Automatic monotone-phase fallback previously selected Table.
                Preserve native global solving for an admissible layout; explicit
                --multispace force can still run the phases with C68MT. *)
             let monotone=if config.multispace="auto" && Lazy.force global_backend=Config.C68mt then None
               else Monotone_space.prepare ~check ~families ?sum_cap:!working_sum_cap net {profile with multispace=config.multispace} plan in
             (match monotone with
              | None->report_multispace info;global ()
              | Some monotone->
                let details=Monotone_space.diagnostics monotone in
                report_multispace (`Assoc(["enabled",`Bool true;"reason",`String "certified_monotone_phases"]@details));
                let local_progress ?(details=[]) phase step=progress ~details:(selection @ details) phase step in
                match (try Ok(solve profile ~selection ~progress:local_progress ~population ~monotone (Lazy.force global_backend) plan)
                  with Monotone_space.Reject reason->Error reason
                     | Error(Bound_exceeded,_)->Error "phase_domain_exceeded"
                     | Error(Out_of_memory,_) | Out_of_memory->Error "phase_memory_limit") with
                | Ok result->result
                | Error reason->report_multispace (`Assoc(["enabled",`Bool false;"reason",`String reason]@details));
                  Gc.full_major();global ())
           | Ok multispace->
             let variables=Multispace.required_variables multispace in
             let backend=Config.backend (Z.of_int variables) in
             let details=Multispace.diagnostics multispace in
             report_multispace (`Assoc(["enabled",`Bool true;"reason",`String "certified_two_modes"] @ details));
             let local_progress ?(details=[]) phase step=progress ~details:(selection @ details) phase step in
             match (try Ok (solve profile ~selection ~progress:local_progress ~population ~multispace backend plan)
                    with Error(Bound_exceeded,_) -> Error "local_domain_exceeded"
                       | Error(Out_of_memory,_) | Out_of_memory -> Error "local_memory_limit") with
             | Ok result->result
             | Error reason->
               report_multispace (`Assoc(["enabled",`Bool false;"reason",`String reason] @ details));
               Gc.full_major();
               if backend=Config.C68mt then Robdds.C68MT.collect();
               global ()
         end in
       try run () with
       | Bound.Overflow _ when Option.is_some population->
         Gc.full_major();Robdds.C68MT.collect();
         attempt ~allow_population:false floors
       | Bound.Overflow witness->
         let floors=Option.value ~default:(initial_floors net config) floors in
         let pumping=if early_enabled && not !growing_cycle_certified &&
           List.mem config.exam ["CTLCardinality";"CTLFireability"] then
           let places=List.filter_map(fun (v:Bound.violation)->
             if v.certified then None else Some v.place)witness.violations in
           if places=[] then None else
           Explicit.growing_cycle ~check ~deadline:(Unix.gettimeofday()+.min 2. (config.timeout*.0.02))
             net ~event:witness.transition ~places
         else None in
         let coverage=match pumping with
          | Some(prefix,cycle)->
            growing_cycle_certified:=true;
            let events ids=`List(List.map(fun id->`String id)ids) in
            let proof=`Assoc["kind",`String "verified_growing_cycle";
              "prefix",events prefix;"cycle",events cycle] in
            bound_history:=proof::!bound_history;persist_history();
            report ~details:["proof",proof] "properties" (Some "unbounded_ctl_coverability");
            let exception Coverability_budget in
            let until=Unix.gettimeofday()+.min 12. (config.timeout*.0.05) in
            let check_cover ()=check();if Unix.gettimeofday()>=until then raise Coverability_budget in
            (try answer_coverable_reachability (Coverability.analyze ~check:check_cover net)
             with Coverability_budget->None)
          | None->None in
         (match coverage with
          | Some result->result
          | None->match coverability_action floors with
          | Some(`Result result)->result
          | Some(`Retry next)->
            Gc.full_major();Gc.full_major();
            if Lazy.force global_backend=Config.C68mt then Robdds.C68MT.collect();
            attempt(Some next)
          | None->
            let next=expand_bounds profile floors witness in
            Gc.full_major();Gc.full_major();
            if Lazy.force global_backend=Config.C68mt then Robdds.C68MT.collect();
            attempt(Some next))
   in
   (try attempt None with
    | Status.Error(status,message) when !bound_history<>[] ->persist_history();raise(Adaptive_error(status,message,history_json()))
    | Out_of_memory when !bound_history<>[] ->persist_history();raise(Adaptive_error(Out_of_memory,"out of memory after adaptive bound expansion",history_json())))
 end
