open Status
open Solver_common
open Solver_backend_types
module Make (B : Bdd) = struct
module Forward = Ltl_reachability.Make(B)

let run ~auto_strategy_requested ~backend ~bound_queries ~bound_witnesses ~certified_predicates ~check ~(config:Config.t)
  ~coverability_verdicts ~early_enabled ~early_ltl ~generic_formula ~monotone ~multispace ~native ~net ~parsed
  ~(persist:string -> Yojson.Safe.t -> unit) ~plan ~population ~prepare_progress ~profile_events ~profile_phase
  ~(progress:?details:(string * Yojson.Safe.t) list -> string -> string option -> unit) ~properties ~publish_bound
  ~report_multispace ~sample_bdd_progress ~selection ~start ~state_space_proofs ~sum_cap ~table_checkpoint:_
  ~table_details ~verified_fireability ~(with_history:Yojson.Safe.t -> Yojson.Safe.t) () = match monotone,multispace
  with
   | Some phases,_ ->
     let module M=Monotone_space.Make(B) in
     let details=Monotone_space.diagnostics phases in
     let prepared=Unix.gettimeofday() in
     let current=ref ("phase_compile",[]) and next_sample=ref 0. in
     let sample ()=
       let step,fields= !current in
       Progress.write "monotone-space.json" (`Assoc(details @ fields @ table_details() @ ["step",`String step]));
       progress ~details:(details @ fields) "solve" (Some step);
       next_sample:=Unix.gettimeofday()+.10. in
     let report step fields=current:=(step,fields);sample () in
     sample_bdd_progress:=(fun()->if Unix.gettimeofday()>= !next_sample then sample ());
     let result=M.solve ~check ~progress:report ~backend
       ~on_states_complete:(fun value->Progress.exact_metric "states" (`String(Z.to_string value)))
       ~known_max_tokens:(Hashtbl.find_opt state_space_proofs "max_token_per_marking")
       ~known_max_place:(Hashtbl.find_opt state_space_proofs "max_token_in_place") plan net config phases in
     let metrics=["states",result.states;"transitions",result.transitions;
       "max_token_per_marking",result.max_tokens;"max_token_in_place",result.max_place] in
     let fields=List.map(fun(key,value)->key,`String(Z.to_string value))metrics in
     List.iter(fun(key,value)->Progress.exact_metric key value)fields;
     let phases_details=details @ ["completed_phases",`Int result.phases;
       "peak_phase_variables",`Int result.peak_bits;"peak_internal_transitions",`Int result.peak_internal] in
     report_multispace (`Assoc(["enabled",`Bool true;"reason",`String "certified_monotone_phases"]@phases_details));
     with_history(`Assoc(selection @ table_details() @ fields @ [
       "implementation",`String "monotone_multispace";"backend",`String(Config.backend_name backend);
       "variables",`Int result.peak_bits;"state_variables",`Int result.peak_bits;
       "verdicts",`Assoc[];"reachability_complete",`Bool true;"trace",`Null;"nodes",`Null;
       "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(prepared-.parsed);
         "solve",`Float(Unix.gettimeofday()-.prepared);"count_exact",`Float 0.]]))
   | None,Some plan->
     let module M=Multispace.Make(B) in
     let layout=Multispace.diagnostics plan in
     let prepared=Unix.gettimeofday() in
     let solution=M.solve ~check ~backend ~progress:(fun step->progress ~details:layout "solve" (Some step)) plan in
     let solved=Unix.gettimeofday() in
     progress ~details:layout "count_exact" (Some "multispace");
     check();
     let states=M.count solution in
     Progress.exact_metric "states" (`String(Z.to_string states));
     let transitions,max_tokens,max_place=M.state_space_metrics ~check solution in
     List.iter(fun (key,value)->Progress.exact_metric key (`String(Z.to_string value)))
       ["transitions",transitions;"max_token_per_marking",max_tokens;"max_token_in_place",max_place];
     let counted=Unix.gettimeofday() in
     let metrics=M.timings solution in
     check();
     report_multispace (`Assoc(["enabled",`Bool true;"reason",`String "certified_two_modes"] @ layout @ metrics));
     with_history (`Assoc(selection @ table_details () @ [
       "implementation",`String "multispace";"backend",`String(Config.backend_name backend);
       "states",`String(Z.to_string states);
       "transitions",`String(Z.to_string transitions);
       "max_token_per_marking",`String(Z.to_string max_tokens);
       "max_token_in_place",`String(Z.to_string max_place);
       "verdicts",`Assoc[];"reachability_complete",`Bool true;"trace",`Null;"nodes",`Null;
       "variables",`Int(Multispace.required_variables plan);
       "state_variables",List.assoc "max_local_bits" layout;
       "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(prepared-.parsed);
         "solve",`Float(solved-.prepared);"properties",`Float 0.;
         "count_exact",`Float(counted-.solved);"diagnostics",`Float(Unix.gettimeofday()-.counted)]]))
   | None,None->
   let module S=Symbolic.Make(B) in
   let module P=Property.Make(B) in
   let module Temporal=Ltl.Make(B) in
   let predicates=match population with
     | Some quotient->Population.map_predicates ~check quotient certified_predicates
     | None->certified_predicates in
   let compile_constraint=Property.marking_constraint ~check net in
   let constraints=List.filter_map compile_constraint predicates in
   let probe_and a b =
     if native then B.and_exists_bounded ~work:32_768 B.VarsSet.empty a b
     else
       let exception Work_limit in
       let ticks=ref 32 in
       let check_work ()=check();decr ticks;if !ticks=0 then raise Work_limit in
       try Some(B.with_operation_check ~check:check_work (fun()->B.(&&&) a b))
       with Work_limit->None in
   let and_exists_assign=Some B.and_exists_assign in
   let and_exists_assign_except=Some B.and_exists_assign_except in
   let defer_event_relations=early_enabled && List.mem config.exam
     ["CTLCardinality";"CTLFireability";"LTLCardinality";"LTLFireability";
      "ReachabilityCardinality";"ReachabilityFireability";"UpperBounds"] in
   let compile ?(check_compile=check) ?event_indices plan=S.Compile.compile_prepared ~check:check_compile ~progress:prepare_progress ?profile_events ?event_indices
     ~and_exists_many_bounded:B.and_exists_many_bounded ~and_exists_many:B.and_exists_many ~and_exists_flip_bounded:B.and_exists_flip_bounded
     ?and_exists_assign ?and_exists_assign_except ~automatic:early_enabled ~constraints ~probe_and
     ~defer_event_relations ~backend plan net config in
   let write_order_comparison fields=
     Progress.write "bit-order-comparison.json" (`Assoc fields) in
   let model=match plan with
     | Symbolic.Reduced(reduction,layout,timings)
       when Auto_strategy.bit_order_probe_eligible ~auto_strategy_requested ~native config
         ~transition_count:(Array.length net.Petri.transitions)
         ~required_variables:layout.required ->
       let interleaved=Layout.bit_order layout in
       let contiguous=Layout.contiguous_positions layout in
       let interleaved_plan=Symbolic.Reduced(reduction,{layout with positions=Some interleaved},timings) in
       let contiguous_plan=Symbolic.Reduced(reduction,{layout with positions=Some contiguous},timings) in
       if contiguous=interleaved then begin
         write_order_comparison ["status",`String "skipped";
           "reason",`String "physical_orders_identical";
           "selected_order",`String "transition-interleaved"];
         compile interleaved_plan
       end else begin
         let transition_sample ()=
           let count=Array.length net.Petri.transitions in
           (* Order all transitions as low-cost representatives across four
              bands first, then progressively harder transitions. Both orders
              receive exactly the same sequence and can use their whole budget. *)
           let bands=Array.init 4 (fun band->
             let first=band*count/4 and stop=(band+1)*count/4 in
             List.init (stop-first) (fun offset->first+offset)
             |>List.sort(fun left right->
               let cost index=let tr=net.transitions.(index) in
                 List.length tr.Petri.pre+List.length tr.post+List.length tr.delta in
               let by_cost=Int.compare(cost left)(cost right) in
               if by_cost=0 then Int.compare left right else by_cost)
             |>Array.of_list) in
           let rows=Array.fold_left(fun n band->max n (Array.length band))0 bands in
           Array.concat(Array.to_list(Array.init rows (fun row->
             Array.to_list bands
             |>List.filter_map(fun band->if row<Array.length band then Some band.(row) else None)
             |>Array.of_list))) in
         let sample=transition_sample() in
         let sample_ids=`List(Array.to_list(Array.map(fun i->`String net.transitions.(i).id)sample)) in
         let measure order sample_plan=
           let total_nodes=ref 0 and per_transition=ref [] in
           let initial_state_nodes=ref None in
           let failure=ref None in
           let probe_started=Unix.gettimeofday() in
           let order_deadline=probe_started+.20. in
           Array.iter(fun index->
             if Option.is_none !failure then begin
               check();
               let id=net.transitions.(index).Petri.id in
               let remaining=order_deadline-.Unix.gettimeofday() in
               if remaining<=0. then failure:=Some("order_wall_time",id) else begin
               write_order_comparison ["status",`String "probing";
                 "current_probe",`String order;"current_transition",`String id;
                 "auto_strategy_requested",`Bool auto_strategy_requested;
                 "profile_auto_strat",`Bool config.auto_strat;
                 "native_backend",`Bool native;
                 "sample_transitions",`Int(Array.length sample);"sample_ids",sample_ids;
                 "completed_transitions",`List(List.rev !per_transition)];
               Gc.full_major();Robdds.C68MT.collect();
               let remaining=order_deadline-.Unix.gettimeofday() in
               if remaining<=0. then failure:=Some("order_wall_time",id) else begin
               let before=(Robdds.C68MT.stats()).live_nodes in
               let transition_budget=min 5. remaining in
               let deadline=Unix.gettimeofday()+.transition_budget in
               let exception Probe_budget in
               let probe_check ()=
                 check();
                 if Unix.gettimeofday()>=deadline then raise Probe_budget in
               try
                 let model=Robdds.C68MT.with_deadline ~seconds:transition_budget (fun()->
                   compile ~check_compile:probe_check ~event_indices:[|index|] sample_plan) in
                 ignore model;
                 let after=(Robdds.C68MT.stats()).live_nodes in
                 let nodes=max 0 (Int64.to_int(Int64.sub after before)) in
                 total_nodes:= !total_nodes+nodes;
                 per_transition:=`Assoc["transition",`String id;"native_nodes",`Int nodes]::!per_transition;
                 if Option.is_none !initial_state_nodes then begin
                   probe_check();
                   initial_state_nodes:=Some(B.with_operation_check ~check:probe_check (fun()->
                     B.count_nodes (S.Model.initial model)))
                 end;
                 Gc.full_major();Robdds.C68MT.collect()
               with Probe_budget | Robdds.C_native.Deadline_exceeded->failure:=Some("wall_time",id)
                  | Out_of_memory->failure:=Some("native_memory",id)
               end
               end
             end)sample;
           match !failure with
           | Some(reason,id)->Some(`Assoc["status",`String "budget_exceeded";
               "elapsed_seconds",`Float(Unix.gettimeofday()-.probe_started);
               "order_budget_seconds",`Int 20;"transition_budget_seconds",`Int 5;
               "budget_exhausted",`Bool true;
               "reason",`String reason;"failed_transition",`String id;
               "sample_transitions",`Int(Array.length sample);
               "completed_count",`Int(List.length !per_transition);
               "partial_native_nodes",`Int !total_nodes;
               "initial_state_nodes",Option.fold ~none:`Null ~some:(fun n->`Int n) !initial_state_nodes;
               "per_transition",`List(List.rev !per_transition)])
           | None->Some(`Assoc["status",`String "completed";
               "elapsed_seconds",`Float(Unix.gettimeofday()-.probe_started);
               "order_budget_seconds",`Int 20;"transition_budget_seconds",`Int 5;
               "budget_exhausted",`Bool false;
               "sample_transitions",`Int(Array.length sample);
               "sample_ids",sample_ids;"native_nodes",`Int !total_nodes;
               "completed_count",`Int(List.length !per_transition);
               "initial_state_nodes",Option.fold ~none:`Null ~some:(fun n->`Int n) !initial_state_nodes;
               "per_transition",`List(List.rev !per_transition)]) in
         write_order_comparison ["status",`String "probing";
           "current_probe",`String "transition-interleaved";
           "sample_transitions",`Int(Array.length sample);"sample_ids",sample_ids];
         let interleaved_result=measure "transition-interleaved" interleaved_plan in
         write_order_comparison ["status",`String "probing";
           "current_probe",`String "transition-contiguous";
           "sample_transitions",`Int(Array.length sample);"sample_ids",sample_ids;
           "interleaved",Option.value ~default:`Null interleaved_result];
         let contiguous_result=measure "transition-contiguous" contiguous_plan in
         let number key json=match json with `Assoc fields->List.assoc_opt key fields|_->None in
         let metric key result=Option.bind result (number key) in
         let completed result=Option.fold ~none:false ~some:(fun r->number "status" r=Some(`String "completed"))result in
         let integer_field key result=match metric key result with
           | Some(`Int value)->Some value | _->None in
         let bool_field key result=metric key result=Some(`Bool true) in
         let probe_result result : Auto_strategy.bit_order_probe_result={
           completed_transitions=Option.value ~default:0 (integer_field "completed_count" result);
           all_transitions_completed=completed result;
           budget_exhausted=bool_field "budget_exhausted" result;
           total_native_nodes=integer_field "native_nodes" result;
           initial_state_nodes=integer_field "initial_state_nodes" result} in
         let interleaved_probe=probe_result interleaved_result
         and contiguous_probe=probe_result contiguous_result in
         let choice,selection_reason=Auto_strategy.select_bit_order
           ~interleaved:interleaved_probe ~contiguous:contiguous_probe in
         let interleaved_count=interleaved_probe.completed_transitions
         and contiguous_count=contiguous_probe.completed_transitions in
         let choose_contiguous=choice=Auto_strategy.Transition_contiguous in
         let chosen=if choose_contiguous then "transition-contiguous" else "transition-interleaved" in
         let both_failed=not(completed interleaved_result || completed contiguous_result) in
         write_order_comparison ["status",`String(if both_failed then "both_probes_exceeded_budget" else "completed");
           "comparison",`String "runtime_options_sampled_transitions";
           "auto_strategy_requested",`Bool auto_strategy_requested;
           "profile_auto_strat",`Bool config.auto_strat;
           "native_backend",`Bool native;
           "sample_transitions",`Int(Array.length sample);
           "sample_ids",sample_ids;
           "interleaved",Option.value ~default:`Null interleaved_result;
           "contiguous",Option.value ~default:`Null contiguous_result;
           "selected_order",`String chosen;
           "selection_reason",`String selection_reason;
           "selection_metric",`String "completed_transition_count_then_budget_then_total_native_nodes_then_initial_state_nodes";
           "candidate_transition_count",`Int(Array.length sample);
           "completed_count_interleaved",`Int interleaved_count;
           "completed_count_contiguous",`Int contiguous_count;
           "model_reused",`Bool false;
           "full_model_compiled_once",`Bool true];
         let selected_plan=if choose_contiguous then contiguous_plan else interleaved_plan in
         (* Probe models are deliberately partial and cannot be reused as the
            complete transition system. Only the winning full model is built. *)
         compile selected_plan
       end
     | _->
       if auto_strategy_requested && config.encoding="binary" && config.order="transition-interleaved" then
         write_order_comparison ["status",`String "skipped";
           "reason",`String "probe_conditions_not_met";
           "auto_strategy_requested",`Bool auto_strategy_requested;
           "profile_auto_strat",`Bool config.auto_strat;
           "native_backend",`Bool native;
           "backend",`String(Config.backend_name backend);
           "transitions",`Int(Array.length net.Petri.transitions);
           "variables",`String(Z.to_string(Symbolic.required_variables plan))];
       compile plan in
   let domain_details=S.Diagnostics.constraint_diagnostics model in
   let domain_details=if certified_predicates=[] then domain_details else
     domain_details @ ["learned_predicates",`Int(List.length certified_predicates);
       "not_preserved_by_quotient",`Int(List.length certified_predicates-List.length predicates);
       "not_translated",`Int(List.length predicates-List.length constraints)] in
   if domain_details<>[] then begin
     Progress.write "certified-domain.json" (`Assoc domain_details);
     progress ~details:domain_details "prepare" (Some "certified_marking_constraints")
   end;
   check();
   let ltl_on_the_fly =
     List.mem config.exam ["LTLCardinality";"LTLFireability"] &&
     match S.Model.reduction model with
     | Some reduction ->
       Array.for_all2 (||) (Reduction.certified reduction) (Reduction.invariant_bounds reduction)
     | None -> false in
   let native_start=if native then Some(Robdds.C68MT.stats()) else None in
   let liveness_targets=if config.exam="Liveness" && Option.is_none generic_formula then
       Some(Liveness_symmetry.representatives ~check net)
     else None in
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
       List.map(fun (p:Property.t)->match Hashtbl.find_opt coverability_verdicts p.id with
         | Some (`Bool answer)->{p with formula=if answer then Property.True else Property.False}
         | _->p)formulas) in
   let fireability_queries=lazy(
     let formulas=Lazy.force reachability_properties in
     let queries=List.filter_map(fun (p:Property.t)->
       Option.map(fun (goal,answer)->goal,(p.id,`Bool answer))
         (Property.fireability_witness p.formula))formulas in
     if List.length queries=List.length formulas then queries else []) in
   let conjunctive_fireability_targets formula =
     let rec collect acc = function
       | Property.And formulas->List.fold_left(fun result formula->
           match result with None->None | Some acc->collect acc formula)(Some acc)formulas
       | Property.EF target when Property.fireability_predicate target->Some(target::acc)
       | Property.True->Some acc
       | _->None in
     match collect [] formula with Some(_::_ as goals)->Some(List.rev goals) | _->None in
   (* On layouts admitted by compression, stop when all verdicts have
      witnesses. Unresolved queries still use the ordinary fixed point. *)
   let witness_search=match S.Model.reduction model with
     | Some reduction when not config.diagnostics && Z.gt (Reduction.before reduction) (Z.of_int 256)
       && Array.for_all Fun.id (Reduction.invariant_bounds reduction) ->
       (match config.exam,generic_formula with
       | "ReachabilityFireability",_ ->
         Some(List.split(Lazy.force fireability_queries))
       | _->None)
     | _->None in
   let quasi_liveness_witnesses=match config.exam,S.Model.reduction model with
     | "QuasiLiveness",Some reduction when not config.diagnostics
         && Z.gt (Reduction.before reduction) (Z.of_int 256)
         && Array.for_all Fun.id (Reduction.invariant_bounds reduction) ->
       (match generic_formula with
        | Some formula->conjunctive_fireability_targets formula
        | None->Some(Array.to_list(Array.map(fun (tr:Petri.transition)->
            Property.Fireable[tr.id])net.transitions)))
     | _->None in
   let exception Witnessed of (string * Yojson.Safe.t) list * Yojson.Safe.t option in
   let on_states=match quasi_liveness_witnesses with
     | Some goals->
       let remaining=ref goals in
       fun states->
         remaining:=List.filter(fun goal->
           check();B.equals B.f (P.evaluate ~check model states goal)) !remaining;
         if !remaining=[] then raise(Witnessed(
           ["QuasiLiveness",`Bool true],Some(`Assoc[
             "kind",`String "verified_quasi_liveness_witnesses";
             "targets",`Int(List.length goals)])))
     | None->match witness_search with
     | Some (goals,verdicts) when goals<>[] && config.exam="ReachabilityFireability" ->
       let remaining=ref(List.combine goals verdicts) in
       fun states->
         remaining:=List.filter(fun (goal,answer)->
           check();
           if B.equals B.f (P.evaluate ~check model states goal) then true
           else begin Progress.verdict answer;false end
         ) !remaining;
         if !remaining=[] then raise(Witnessed(verdicts,None))
     | Some (goals,verdicts) when goals<>[] ->
       let remaining=ref goals in
       fun states->
         remaining:=List.filter(fun goal->check();B.equals B.f (P.evaluate ~check model states goal)) !remaining;
         if !remaining=[] then raise(Witnessed(verdicts,None))
     | _->fun _->() in
   let sample_fireability=match S.Model.reduction model with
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
           let now=Unix.gettimeofday() and round=S.Diagnostics.rounds model in
           if now>= !next_sample || (round<=4 && round<> !previous_round) then begin
             previous_round:=round;
             List.iter(fun (goal,answer)->
               if not(Hashtbl.mem verified_fireability goal) then begin
                 check();
                 let target=P.evaluate ~check model reached goal in
                 match S.Witness.witness ~check ~allow_incomplete:true model ~reached ~target with
                 | None->()
                 | Some(transitions,markings)->
                   if not(holds (List.hd(List.rev markings)) goal) then
                     fail Internal_error "fireability witness does not satisfy its goal";
                   Hashtbl.add verified_fireability goal transitions
               end;
               if Hashtbl.mem verified_fireability goal then Progress.verdict answer
             )queries;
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
   let on_states=
     if not early_enabled || config.exam<>"StableMarking" || Option.is_some generic_formula ||
        Option.is_some population then on_states else
     let candidates=Array.to_list(Array.mapi(fun i (p:Petri.place)->i,p)net.places) in
     let queue=Queue.create () in
     List.iter(fun candidate->Queue.add candidate queue)candidates;
     let changed=ref 0 and last_round=ref (-1) and next_probe=ref 0. in
     fun states->
       on_states states;
       let now=Unix.gettimeofday() and round=S.Diagnostics.rounds model in
       if round<> !last_round && now>= !next_probe && not(B.equals B.f states) then begin
         last_round:=round;
         for _=1 to min 64 (Queue.length queue) do
           check();
           let i,(place:Petri.place)=Queue.take queue in
           let initial_value=S.Model.token_value model i place.initial in
           (* These sets contain only reached markings. Finding one outside
              the initial value proves variation even before saturation. *)
           match probe_and states (B.not' initial_value) with
           | Some different when not(B.equals B.f different)->incr changed
           | _->Queue.add (i,place) queue
         done;
         next_probe:=Unix.gettimeofday()+.0.5;
         progress ~details:["changed_places",`Int !changed;"stable_candidates",`Int(Queue.length queue)]
           "properties" (Some "stable_marking_variation");
         if Queue.is_empty queue then begin
           let verdict="StableMarking",`Bool false in
           Progress.verdict verdict;
           raise(Witnessed([verdict],Some(`Assoc["kind",`String "symbolic_variation_witnesses";
             "changed_places",`Int !changed])))
         end
       end in
   let relation_groups=if S.Model.relation_partition_count model=0 then [] else
     ["relation_groups",`Int(S.Model.relation_partition_count model)] in
   let fusion=["assignment_fusion",S.Diagnostics.assignment_fusion_json model] in
   progress ~details:(fusion @ relation_groups) "solve" None;
   let image_cache_profile=
     if native && Sys.getenv_opt "MCC_PROFILE_IMAGE_CACHE"=Some "1" then begin
       let checkpoint=Progress.create ~filename:"image-cache-profile.json" ~started:start () in
       let relation=if config.relation="global" then begin
         checkpoint "solve" (Some "build_global_relation");
         let started=Unix.gettimeofday() in
         let relation=Symbolic.Deferred.force (S.Model.global model) in
         let built=Unix.gettimeofday() in
         let details=["global_build_seconds",`Float(built-.started)] in
         checkpoint ~details "solve" (Some "count_global_nodes");
         let nodes=B.count_nodes relation in
         ("global_nodes",`Int nodes)::("global_count_seconds",`Float(Unix.gettimeofday()-.built))::details
       end else if S.Model.relation_partition_count model=0 then relation_groups else
         let masks=S.Model.relation_quantification_masks model |> List.sort_uniq compare in
         ("quantification_masks",`Int(List.length masks))::relation_groups in
       let before=Robdds.C68MT.stats() in
       let started=Unix.gettimeofday() in
       let next_sample=ref started in
       Some(fun ~force round->
         let now=Unix.gettimeofday() in
         if force || now >= !next_sample then begin
           next_sample:=now+.10.;
           let details=["round",`Int round;"symbolic_images",`Int (S.Diagnostics.images model);
             "profiled_seconds",`Float(now-.started);
             "native",native_phase before (Robdds.C68MT.stats())] @ relation in
           checkpoint ~details "solve" None
         end)
     end else None in
   let shortcut_memory_skips=ref 0 and shortcut_time_skips=ref 0 in
   let resume_details=ref [] in
   let shortcut_budget_details ()=
     ["shortcut_memory_skips",`Int !shortcut_memory_skips;
      "shortcut_time_skips",`Int !shortcut_time_skips] in
   let sample_round round=round<=4 || round mod 16=0 in
   let on_round round=
     if sample_round round then begin
       let memory_details=match native_start with
         | None->[]
         | Some before->["native",native_phase before (Robdds.C68MT.stats())] in
       progress ~details:(
         ["symbolic_images",`Int (S.Diagnostics.images model);
          "symbolic_skipped_images",`Int (S.Diagnostics.skipped_images model);
          "symbolic_rounds",`Int (S.Diagnostics.rounds model);
          "pending_peak_batches",`Int (S.Diagnostics.queue_peak model)] @ S.Diagnostics.block_power_metrics model @
          shortcut_budget_details () @ !resume_details @ fusion @ relation_groups @ memory_details)
         "solve" (Some ("round "^string_of_int round))
     end;
     Option.iter(fun sample->sample ~force:false round)image_cache_profile in
   let bfs_profile=match Sys.getenv_opt "MCC_PROFILE_BFS" with
     | Some value->value="1"
     | None->(not native || config.exam="ReachabilityDeadlock" ||
         (config.exam="StateSpace" && config.encoding="nupn" && config.relation="partitioned"))
         && Option.is_some(Progress.destination "bfs-profile.json") in
   let node_sample=ref [] in
   let profile=if bfs_profile then
     let checkpoint=Progress.create ~filename:"bfs-profile.json" ~started:start () in
     Some(S.Diagnostics.create_bfs_profile(fun details->
       let native_details=match native_start with
         | None->
           let heap=(Gc.quick_stat()).heap_words in
           ["ocaml_heap_bytes",`Int(heap*(Sys.word_size/8))]
         | Some before->["native",native_phase before (Robdds.C68MT.stats())] in
       let details=("round",`Int (S.Diagnostics.rounds model))::("symbolic_images",`Int (S.Diagnostics.images model))::
         ("symbolic_skipped_images",`Int (S.Diagnostics.skipped_images model))::
         ("overflow_predicates",`Int (S.Diagnostics.overflow_predicates model))::
         ("overflow_static_pruned",`Int (S.Diagnostics.overflow_static_pruned model))::
         (S.Diagnostics.block_power_metrics model @ shortcut_budget_details () @ !resume_details @ details @ native_details @ table_details () @ !node_sample) in
       let phase,step= !profile_phase in
       checkpoint ~details phase step))
     else None in
   let ()=Option.iter(fun p->sample_bdd_progress:=(fun()->S.Diagnostics.sample_bfs_profile_if_due p))profile in
   let on_states=
     if not bfs_profile || native || config.exam<>"StateSpace" then on_states else
     let next=ref 0. in
     fun states->
       on_states states;
       let now=Unix.gettimeofday() in
       if now>= !next then begin
         next:=now+.30.;
         let exception Sample_budget in
         let check_sample ()=check();if Unix.gettimeofday()>=now+.0.1 then raise Sample_budget in
         try
           let nodes=B.with_operation_check ~check:check_sample (fun()->B.count_nodes states) in
           node_sample:=["sampled_nodes",`Int nodes;"nodes_sample_round",`Int(S.Diagnostics.rounds model)]
         with Sample_budget | Out_of_memory->()
       end in
   let profile_frontier=
     if native && Sys.getenv_opt "MCC_PROFILE_LIVE_ROOTS"=Some "1" then begin
       let next=ref 0. and samples=ref [] in
       let memory_file=Option.map (fun path->Filename.concat path "memory.current")
         (Sys.getenv_opt "MCC_MEMORY_CGROUP") in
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
           let sample=`Assoc["round",`Int (S.Diagnostics.rounds model);"elapsed_seconds",`Float(now-.start);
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
         if sample_round (S.Diagnostics.rounds model) then begin
           let target=S.Image.deadlocks ~check model frontier in
           match S.Witness.witness ~check ~allow_incomplete:true model ~reached ~target with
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
   let explore_bounded=
     if native || (early_enabled && config.strategy="block-delta" && Config.local_relation config)
     then Some B.and_exists_bounded
     else None in
   let shortcut_variable_limit=
     if native then Config.variable_capacity Config.C68mt else Z.to_int Config.symbolic_variable_limit in
   let memory=Config.memory_bytes config.memory in
   let resident=Property_schedule.memory_reader () in
   let shortcut_memory ()=max (resident ()) ((Gc.quick_stat()).heap_words*(Sys.word_size/8)) in
   let optional_budget ~seconds ~growth run =
     let before=shortcut_memory () in
     if before>=memory/10*6 then (incr shortcut_memory_skips;None) else
     let limit=min (memory/10*8) (before+growth) in
     let deadline=Unix.gettimeofday()+.seconds in
     let next_sample=ref 0. in
     let exception Shortcut_time in
     let exception Shortcut_memory in
     let check_shortcut () =
       check();
       let now=Unix.gettimeofday() in
       if now>=deadline then raise Shortcut_time;
       if now>= !next_sample then begin
         next_sample:=now+.0.05;
         if shortcut_memory ()>=limit then raise Shortcut_memory
       end in
     try
       check_shortcut();
       let result=Robdds.C68MT.with_deadline ~seconds (fun()->B.with_operation_check ~check:check_shortcut run) in
       check_shortcut();
       if shortcut_memory ()>=limit then raise Shortcut_memory;
       result
     with
     | Shortcut_time | Robdds.C68MT.Deadline_exceeded->incr shortcut_time_skips;None
     | Shortcut_memory | Out_of_memory->
       incr shortcut_memory_skips;
       Gc.full_major();
       if native then Robdds.C68MT.collect();
       None in
   let shortcut_budget run=optional_budget ~seconds:1. ~growth:(min (memory/16) (512*1024*1024)) run in
   let saturation_budget run=optional_budget ~seconds:3. ~growth:(min (memory/8) (1024*1024*1024)) run in
   let resume_schema=
     if early_enabled && Option.is_none population && restartable_profile config plan
     then Symbolic.restart_schema config plan else None in
   let checks_preserved=match B.checkpoint_schema(),resume_schema with
     | Some old,Some schema->Symbolic.restart_checks_preserved old schema
     | _->false in
   let resume,resume_closed=match B.checkpoint_schema() with
     | None->None,None
     | Some _->
       let started=Unix.gettimeofday() in
       let identity=match B.checkpoint_schema(),resume_schema with
         | Some old,Some schema->
           Option.fold ~none:false ~some:(fun (mapping,_)->List.for_all(fun (a,b)->a=b)mapping)
             (Symbolic.restart_mapping old schema)
         | _->false in
       let seed,closed,closure_seconds=Fun.protect ~finally:(fun()->B.clear_checkpoint()) (fun()->
         let seed=Option.bind resume_schema (fun schema->
           optional_budget ~seconds:(min 120. (config.timeout*.0.1)) ~growth:(memory/8)
             (fun()->B.restore_reached schema)) in
         let started=Unix.gettimeofday() in
         (* A failed optional transfer of block watermarks must not discard
            the already reencoded reachable set. *)
         let closed=if Option.is_some seed && checks_preserved then
           Option.map(fun schema->
             let groups=S.Explore.block_transition_ids model in
             let partial=Array.make (Array.length groups) None in
             progress "prepare" (Some "adaptive_block_resume");
             let on_root index epoch root=partial.(index)<-Some(epoch,root) in
             let complete=optional_budget ~seconds:(min 120. (config.timeout*.0.1)) ~growth:(memory/4)
               (fun()->B.restore_closed schema groups ~on_root) in
             if Option.is_none complete && shortcut_memory ()>=memory/10*6 then
               Array.fill partial 0 (Array.length partial) None;
             partial)resume_schema
           else None in
         seed,closed,Unix.gettimeofday()-.started) in
       let reused=Option.fold ~none:0 ~some:(Array.fold_left(fun n root->n+Bool.to_int(Option.is_some root))0)closed in
       resume_details:=["resumed_reachable",`Bool(Option.is_some seed);
         "resume_identity_mapping",`Bool identity;
         "resume_verified",`Bool (Option.is_some seed && checks_preserved);
         "resume_closed_blocks",`Int reused;
         "resume_total_blocks",`Int (Array.length(S.Explore.block_transition_ids model));
         "resume_closure_seconds",`Float closure_seconds;
         "resume_seconds",`Float(Unix.gettimeofday()-.started)];
       progress ~details:!resume_details "prepare" (Some "adaptive_reachability_resume");
       seed,closed in
   let reached_checkpoint=ref None in
   let closed_checkpoint=Hashtbl.create 32 in
   let on_verified=Option.map(fun _ states->reached_checkpoint:=Some states)resume_schema in
   let on_block_closed=Option.map(fun _ index transition_ids epoch root->
     Hashtbl.replace closed_checkpoint index Symbolic.{transition_ids;epoch;root})resume_schema in
   let intersects=Some B.intersects in
   let close_below=if early_enabled && config.strategy="block-delta" then
     Some B.close_below else None in
   let exact_transfer_domain=
     if not early_enabled || config.exam<>"ReachabilityCardinality" then None else
     Option.bind (Petri.connected_unit_transfers ~check net) (fun total->
       if not(Array.for_all(fun bound->Z.geq bound total)(S.Model.bounds model)) then None else
       let exception Domain_budget in
       let deadline=Unix.gettimeofday()+.min 5. (config.timeout*.0.05) in
       let check_domain ()=check();if Unix.gettimeofday()>=deadline then raise Domain_budget in
       let conjoin a b =
         check_domain();
         match probe_and a b with
         | Some joined->joined
         | None->raise Domain_budget in
       (* Every distribution of the conserved tokens can be reached by
          moving each token along a path in the strongly connected graph. *)
       try
         progress "solve" (Some "exact_unit_transfer_domain");
         let domain=B.with_operation_check ~check:check_domain (fun()->
           S.Model.token_sum_domain ~check:check_domain ~conjoin model total) in
         check_domain();
         Option.map(fun domain->domain,total)domain
       with
       | Domain_budget->None
       | Out_of_memory | Error(Out_of_memory,_)->
         Gc.full_major();if native then Robdds.C68MT.collect();None) in
   let backward_verdicts=if Option.is_some exact_transfer_domain then None else
     match config.exam,S.Model.reduction model with
     | ("ReachabilityCardinality"|"ReachabilityFireability"|"CTLCardinality"|"CTLFireability"),Some reduction
       when not config.diagnostics &&
         Array.for_all2 (||) (Reduction.certified reduction) (Reduction.invariant_bounds reduction) ->
       let strategies=ref [] in
       let additional_sums=match sum_cap,population with
         | Some total,None->[Array.init (Array.length net.places) Fun.id,total]
         | _->[] in
       let simplify=if config.bounds="certified" then
         Property.simplify_reachable ~ctl:true ~certify_monotone:early_enabled ~additional_sums ~check net reduction
         else Fun.id in
       let bounded_forward_witness ~check target =
         let exception Probe_budget in
         let deadline=Unix.gettimeofday()+.min 20. (max 1. (config.timeout*.0.01)) in
         let check_probe ()=check();if Unix.gettimeofday()>deadline then raise Probe_budget in
         let initial=S.Model.initial model in
         let rec explore depth reached frontier =
           check_probe();
           let targets=P.evaluate ~check:check_probe model frontier target in
           if not(B.equals B.f targets) then
             S.Witness.witness ~check:check_probe model ~reached ~target:targets
           else if depth>=32 then None
           else
             let next=B.(&&&) (S.Image.post ~check:check_probe model frontier) (B.not' reached) in
             if B.equals B.f next then None
             else explore (depth+1) (B.(|||) reached next) next in
         try explore 0 initial initial with
         | Probe_budget->None
         | Out_of_memory->Gc.full_major();if native then Robdds.C68MT.collect();None in
       let deadlock_witness=lazy(
         let exception Probe_budget in
         let deadline=Unix.gettimeofday()+.90. in
         let check_probe ()=check();if Unix.gettimeofday()>deadline then raise Probe_budget in
         let symbolic ()=
           let initial=S.Model.initial model in
           let rec explore depth reached frontier =
             check_probe();
             let target=S.Image.deadlocks ~check:check_probe model frontier in
             if not(B.equals B.f target) then
               S.Witness.witness ~check:check_probe model ~reached ~target
               |> Option.map(fun (path,markings)->path,List.hd(List.rev markings))
             else if depth=24 then None
             else
               let next=B.(&&&) (S.Image.post model frontier) (B.not' reached) in
               if B.equals B.f next then None
               else explore (depth+1) (B.(|||) reached next) next in
           explore 0 initial initial in
         let witness=try
           match Explicit.sample_deadlocks ~check:check_probe ~samples:512 ~steps:64 net
                 |> Seq.find_map (fun (steps,marking)->Some(List.rev_map fst steps,marking)) with
           | Some _ as witness->witness
           | None->
             if native then begin Gc.full_major();Robdds.C68MT.collect() end;
             symbolic ()
         with Probe_budget | Robdds.C68MT.Deadline_exceeded->None
            | Out_of_memory | Error(Out_of_memory,_)->
              Gc.full_major();
              if native then Robdds.C68MT.collect();
              None in
         Option.map(fun (path,marking)->
           if Array.exists(fun event->Petri.enabled event marking)net.transitions then
             fail Internal_error "CTL deadlock witness has an enabled transition";
           `List(List.map(fun id->`String id)path))witness) in
       let rec deadlock_verdict = function
         | Property.AG condition when simplify (Property.at_deadlock condition)=Property.False ->Some false
         | Property.EF target when simplify (Property.at_deadlock target)=Property.True ->Some true
         | Property.Neg child->Option.map not (deadlock_verdict child)
         | _->None in
       let formulas=Lazy.force reachability_properties in
       let fixedpoint_resumes=ref 0 in
       let report_fixedpoint id operator iteration resolution=
         if resolution="resumed" then incr fixedpoint_resumes;
         progress ~details:["fixedpoint_operator",`String operator;
           "fixedpoint_resumes",`Int !fixedpoint_resumes;
           "fixedpoint_iteration",`Int iteration;"fixedpoint_resolution",`String resolution]
           "properties" (Some id) in
       let domain_cache=P.create_domain_cache model in
       let coi_cache=P.create_coi_cache model in
       let exception Probe_expired in
       let probe (property:Property.t) =
         let remaining=max 0. (config.timeout-.(Unix.gettimeofday()-.start)) in
         let deadline=Unix.gettimeofday()+.min 0.5 (remaining*.0.01) in
         let check_probe ()=check();if Unix.gettimeofday()>=deadline then raise Probe_expired in
         try
           check_probe();
           let formula=simplify property.formula in
           let answer=Robdds.C68MT.with_deadline ~seconds:(max 0. (deadline-.Unix.gettimeofday())) (fun()->
             B.with_operation_check ~check:check_probe (fun()->
               P.holds_initial_from_domain ~cache:domain_cache ?and_exists_bounded ~check:check_probe
                 ~on_fixedpoint:(report_fixedpoint property.id) model formula)) in
           strategies:=`Assoc["property",`String property.id;
             "strategy",`String "bounded-demand-directed-fixedpoint"]::!strategies;
           Some(Property_result.publish (property.id,`Bool answer))
         with Probe_expired | Robdds.C68MT.Deadline_exceeded | Property_schedule.Slice (Property_schedule.Time | Work)->None
            | Out_of_memory | Error(Out_of_memory,_)->
              P.clear_domain_cache domain_cache;
              P.clear_coi_cache coi_cache;
              Gc.full_major();
              if native then Robdds.C68MT.collect();
              None in
       let solve_property ~check (property:Property.t)=
         let formula=simplify property.formula in
         progress ~details:["simplified",`Bool(formula<>property.formula)]
           "properties" (Some property.id);
         let terminal=if config.bounds<>"certified" || Option.is_some population then None else
           Option.bind (deadlock_verdict formula) (fun verdict->
             Option.map(fun trace->verdict,trace)(Lazy.force deadlock_witness)) in
         match terminal with
         | Some(answer,trace)->
           strategies:=`Assoc["property",`String property.id;
             "strategy",`String "verified_deadlock_witness";"transitions",trace]::!strategies;
           Property_result.publish (property.id,`Bool answer)
         | None->
           let counterexample=match Property.fireability_witness formula with
             | Some(target,false)->bounded_forward_witness ~check target
             | _->None in
           (match counterexample with
            | Some(transitions,_)->
              strategies:=`Assoc["property",`String property.id;
                "strategy",`String "bounded_forward_counterexample";
                "depth",`Int(List.length transitions)]::!strategies;
              Property_result.publish (property.id,`Bool false)
            | None->match P.holds_initial_coi ~cache:coi_cache ~check model formula with
              | Some(answer,details)->strategies:=`Assoc["property",`String property.id;"coi",details]::!strategies;
                Property_result.publish (property.id,`Bool answer)
              | None->strategies:=`Assoc["property",`String property.id;
                  "strategy",`String "demand-directed-ctl-fixedpoint"]::!strategies;
                Property_result.publish (property.id,`Bool(P.holds_initial_from_domain ~cache:domain_cache
                  ?and_exists_bounded ~check
                  ~on_fixedpoint:(report_fixedpoint property.id) model formula))) in
       let probes=List.map(fun property->property,probe property)formulas in
       let reclaim ()=Gc.full_major();if native then Robdds.C68MT.collect() in
       let defer (p:Property.t) round why =
         let reason=match why with Property_schedule.Time->"time"
           | Work->"work"
           | Memory->P.clear_domain_cache domain_cache;P.clear_coi_cache coi_cache;"memory" in
         progress ~details:["pass",`Int round;"reason",`String reason;
           "fixedpoint_resumes",`Int !fixedpoint_resumes]
           "properties" (Some ("deferred "^p.id)) in
       let deadline_json (snapshot:Robdds.C68MT.deadline_snapshot) =
         let ns value=`Intlit(Int64.to_string value) in
         let seconds start finish =
           `Float(Int64.to_float(Int64.sub finish start)/.1e9) in
         `Assoc["valid",`Bool snapshot.valid;
           "scope_id",`Intlit(Int64.to_string snapshot.scope_id);
           "raised_scope_id",`Intlit(Int64.to_string snapshot.raised_scope_id);
           "raised_at_monotonic_ns",ns snapshot.raised_at_ns;
           "raised_scope_started_ns",ns snapshot.raised_scope_started_ns;
           "raised_scope_requested_until_ns",ns snapshot.raised_scope_requested_until_ns;
           "raised_scope_until_ns",ns snapshot.raised_scope_until_ns;
           "raised_scope_expired",`Bool snapshot.raised_scope_expired;
           "started_monotonic_ns",ns snapshot.started_ns;
           "requested_until_monotonic_ns",ns snapshot.requested_until_ns;
           "effective_until_monotonic_ns",ns snapshot.until_ns;
           "ended_monotonic_ns",ns snapshot.ended_ns;
           "expired_at_monotonic_ns",ns snapshot.expired_at_ns;
           "expired_by_worker_id",(if snapshot.expired then `Int snapshot.expired_by_worker
             else `Null);
           "requested_seconds",seconds snapshot.started_ns snapshot.requested_until_ns;
           "effective_seconds",seconds snapshot.started_ns snapshot.until_ns;
           "elapsed_seconds",seconds snapshot.started_ns snapshot.ended_ns;
           "clamped_by_enclosing_deadline",`Bool(snapshot.requested_until_ns>snapshot.until_ns);
           "c_poll_observed_expiration",`Bool snapshot.expired] in
       Progress.append_jsonl "ctl-deadline-journal.jsonl" (`Assoc[
         "event",`String "scheduler_started";
         "global_budget_seconds",`Float(max 0.(start+.config.timeout-.Unix.gettimeofday()));
         "max_deferred_attempts",`Int Property_schedule.max_deferred_attempts;
         "pending_properties",`Int(List.length formulas)]);
       let on_attempt ~(query:Property.t) (attempt:Property_schedule.attempt) =
         Progress.append_jsonl "ctl-deadline-journal.jsonl" (`Assoc[
           "event",`String "attempt";
           "property",`String query.id;
           "pass",`Int attempt.pass;
           "deferred_attempts",`Int attempt.deferred_attempts;
           "outcome",`String attempt.outcome;
           "termination_source",`String attempt.termination_source;
           "budget_seconds",`Float attempt.budget_seconds;
           "elapsed_seconds",`Float attempt.elapsed_seconds;
           "exception",(match attempt.exception_message with None->`Null|Some message->`String message);
           "c_deadline",deadline_json attempt.native_deadline]) in
       let verdicts=Property_schedule.solve ~retry_work:early_enabled ~wide_slices:true
         ~on_attempt ~check ~deadline:(start+.config.timeout)
         ~memory:(Config.memory_bytes config.memory) ~reclaim ~defer probes (fun ~check property->
           B.with_native_operation_check ~check (fun()->solve_property ~check property)) in
       Some (verdicts,`List(List.rev !strategies),P.domain_cache_hits domain_cache)
     | _->None in
   let preparation=ref [] in
   let ltl_profile=if List.mem config.exam ["LTLCardinality";"LTLFireability"] &&
       (Sys.getenv_opt "MCC_PROFILE_LTL"=Some "1" ||
        ((early_enabled || config.profile_robdd_ops) && Option.is_some(Progress.destination "ltl-profile.json"))) then
     let checkpoint=Progress.create ~filename:"ltl-profile.json" ~started:start () in
     Some(fun details->checkpoint ~details:(("preparation",`List(List.rev !preparation))::details) "properties" (Some "ltl"))
     else None in
   let native_status=ref [] and next_sample=ref 0. and next_collection=ref 0. in
   let temporal_baseline=ref None in
   let forced_collections=ref 0 in
   let memory_status ()=
     let heap=Int64.mul (Int64.of_int (Gc.quick_stat()).heap_words)
       (Int64.of_int(Sys.word_size/8)) in
     ["rss_bytes",`Int(Property_schedule.resident_bytes ());
      "ocaml_heap_bytes",`Intlit(Int64.to_string heap)] @
     (if native then !native_status else table_details ()) in
   let sample_memory ?(force=false) ()=
     let now=Unix.gettimeofday() in
     if native && (force || now>= !next_sample) then begin
       next_sample:=now+.2.;
       let before=Robdds.C68MT.stats() in
       let heap_bytes=Int64.mul (Int64.of_int (Gc.quick_stat()).heap_words)
         (Int64.of_int(Sys.word_size/8)) in
       let collect=not force && now>= !next_collection &&
         (before.memory_bytes>=Int64.div before.memory_limit 2L ||
          heap_bytes>=Int64.of_int(Config.memory_bytes config.memory / 8)) in
       let after=if collect then begin
         next_collection:=now+.30.;
         Gc.full_major();
         Robdds.C68MT.collect();
         incr forced_collections;
         Robdds.C68MT.stats()
       end else before in
       let i64 n=`Intlit(Int64.to_string n) in
       native_status:=["native_memory",`Assoc[
         "bytes",i64 after.memory_bytes;"limit",i64 after.memory_limit;
         "live_nodes",i64 after.live_nodes;"collections",i64 after.collections;
         "forced_collections",`Int !forced_collections;
         "ocaml_heap_bytes",i64 heap_bytes]] @
         (match !temporal_baseline with
          | Some before when config.profile_robdd_ops->["temporal_native_delta",native_phase before after]
          | _->[])
     end in
   let check_ltl ()=check();sample_memory() in
   let reclaim ()=Gc.full_major();if native then Robdds.C68MT.collect();sample_memory ~force:true () in
   let snapshot_domain phase =
     Option.iter(fun emit->
       try
         sample_memory ~force:true ();
         let sample=`Assoc(("phase",`String phase)::memory_status ()) in
         preparation:=sample::!preparation;
         emit ["current",sample;"completed",`List []]
       with Out_of_memory | Sys_error _ | Unix.Unix_error _->())ltl_profile in
   let ltl_forward_details : (string * Yojson.Safe.t) list ref=ref [] in
   let ltl_on_the_fly=ref ltl_on_the_fly in
   let ltl_forward_state=ref None in
   let forward_budget=Ltl_reachability.budget ~timeout:config.timeout in
   let ltl_final_root=ref None in
   let forward_slice_history=ref [] and temporal_window=ref `Null and domain_window=ref `Null in
   let temporal_history=ref [] in
   let write_ltl_run_profile ()=
     let counters=Option.map Forward.counters !ltl_forward_state in
     Progress.write "ltl-run-profile.json" (`Assoc[
       "phase",`String "properties";
       "step",`String "ltl_run_metrics";
       "elapsed_seconds",`Float(Unix.gettimeofday()-.start);
       "forward_reachability",`Assoc !ltl_forward_details;
       "forward_slice_events",`List(List.rev !forward_slice_history);
       "forward_total_seconds",(match counters with None->`Float 0.|Some c->`Float c.seconds);
       "forward_total_slices",(match counters with None->`Int 0|Some c->`Int c.slices);
       "domain_window",!domain_window;
       "temporal_window",!temporal_window;
       "temporal_windows",`List(List.rev !temporal_history)]) in
   let run_forward_slice ~check ~seconds ~memory ~reclaim state =
     let started=Unix.gettimeofday() in
     let before=if native then Some(Robdds.C68MT.stats()) else None in
     let save outcome =
       let counters=Forward.counters state in
       let after=if native then Some(Robdds.C68MT.stats()) else None in
       let fields=["index",`Int counters.slices;"budget_seconds",`Float seconds;
         "elapsed_seconds",`Float(Unix.gettimeofday()-.started);
         "forward_cumulative_seconds",`Float counters.seconds;
         "forward_resumes",`Int counters.resumes;"outcome",`String outcome;
         "rss_bytes",`Int(Property_schedule.resident_bytes ())] in
       let fields=match before,after with
         | Some before,Some after->fields @ ["native_delta",native_phase before after;
             "native_memory_start_bytes",`Intlit(Int64.to_string before.memory_bytes);
             "native_memory_end_bytes",`Intlit(Int64.to_string after.memory_bytes);
             "live_nodes_start",`Intlit(Int64.to_string before.live_nodes);
             "live_nodes_end",`Intlit(Int64.to_string after.live_nodes)]
         | _->fields in
       forward_slice_history:=`Assoc fields::!forward_slice_history;
       ltl_forward_details:=["budget_seconds",`Float forward_budget;
         "seconds",`Float counters.seconds;"slices",`Int counters.slices;
         "resumes",`Int counters.resumes;"last_slice_outcome",`String outcome;
         "last_slice_seconds",`Float(Unix.gettimeofday()-.started);
         "slice_events",`List(List.rev !forward_slice_history)];
       write_ltl_run_profile () in
     try
       let outcome=Forward.slice ~check ~seconds ~memory ~reclaim state in
       save(match outcome with Forward.Pending->"pending"|Forward.Complete _->"complete"|Forward.Disabled->"disabled");
       outcome
     with exn->save("raised:"^Printexc.to_string exn);raise exn in
   let reached,early=match exact_transfer_domain with
   | Some(domain,_)->Some domain,None
   | None when !ltl_on_the_fly->
     (* Keep optional closure checkpoints ready, but compile the certified
        universe and give every temporal property a first turn before
        spending any time on global reachability. *)
     let forward_model=S.Model.with_block_delta model in
     let state=Forward.create ~initial:(S.Model.initial model)
       ~blocks:(Array.length(S.Model.event_groups model))
       ~run:(fun ~check ~checkpoint ~on_reached ~on_closed->
         B.with_native_operation_check ~check (fun()->
           S.Explore.explore ~check ~on_round ~on_states
             ~resume:checkpoint.Forward.reached ~resume_verified:true
             ~resume_closed:checkpoint.closed ~on_reached
             ~on_block_closed:(fun index _ epoch root->on_closed index epoch root)
             ~and_exists_bounded:B.and_exists_bounded ?intersects
             ~close_below:B.close_below ~shortcut_budget ~saturation_budget
             ~shortcut_variable_limit ?profile forward_model)) in
     ltl_forward_state:=Some state;
     ltl_forward_details:=["budget_seconds",`Float forward_budget;
       "seconds",`Float 0.;"slices",`Int 0;"resumes",`Int 0;
       "status",`String "waiting_for_temporal_pass"];
     write_ltl_run_profile ();
     progress "solve" (Some "ltl_product_on_the_fly");
        snapshot_domain "before_domain";
        let domain_started=Unix.gettimeofday() in
        let domain_native_before=if native then Some(Robdds.C68MT.stats()) else None in
        let domain_status=ref "running" and domain_nodes=ref `Null in
        let domain_mode=Option.value ~default:(`String "strict")
          (List.assoc_opt "ltl_domain" domain_details) in
        let report_domain ()=
          try
            let fields=["status",`String !domain_status;"mode",domain_mode;"root_nodes",!domain_nodes;
              "elapsed_seconds",`Float(Unix.gettimeofday()-.domain_started);
              "rss_bytes",`Int(Property_schedule.resident_bytes ())] in
            let fields=match domain_native_before with
              | None->fields
              | Some before->fields @ ["native_delta",native_phase before (Robdds.C68MT.stats())] in
            domain_window:=`Assoc fields;
            write_ltl_run_profile ()
          with Out_of_memory | Sys_error _->() in
        domain_window:=`Assoc["status",`String "running";"mode",domain_mode;
          "started_elapsed_seconds",`Float(domain_started-.start)];
        write_ltl_run_profile ();
        let domain=Fun.protect ~finally:report_domain (fun()->
          try
            let domain=B.with_operation_check ~check:check_ltl (fun()->S.Model.domain model) in
            (* Keep reporting cheap even when a large constructed universe
               nearly exhausts the native manager. *)
            if native && (Robdds.C68MT.stats()).live_nodes<=1_000_000L then
              domain_nodes:=`Int(B.count_nodes domain);
            domain_status:="complete";
            domain
          with exn->domain_status:=(match exn with
            | Out_of_memory | Error(Out_of_memory,_)->"out_of_memory"
            | Robdds.C68MT.Deadline_exceeded | Error(Timeout,_)->"timeout"
            | _->"raised:"^Printexc.to_string exn);
            raise exn) in
        snapshot_domain "after_domain";
        Some domain,None
   | None->match backward_verdicts with
   | Some (verdicts,strategies,cache_hits)->None,Some (`Verdicts(verdicts,Some(`Assoc[
       "kind",`String "property-directed-backward-fixpoints";
       "properties",`Int(List.length verdicts);"strategies",strategies;
       "domain_cache_hits",`Int cache_hits])))
   | None->try
       profile_phase:=("solve",Some "explore");
       Some(S.Explore.explore ~check ~on_round ~on_states ?on_frontier ?and_exists_bounded:explore_bounded
         ?resume ~resume_verified:checks_preserved ?resume_closed ?on_verified ?on_block_closed ?intersects ?close_below
         ~shortcut_budget ~saturation_budget ~shortcut_variable_limit
         ~on_bound_exceeded:(fun witness->raise(Bound.Overflow witness)) ?profile model),None
     with
     | Bound.Overflow _ as error->
       (match resume_schema,!reached_checkpoint with
        | Some schema,Some root->
          B.save_reached schema root (Hashtbl.to_seq_values closed_checkpoint |> List.of_seq)
        | _->());
       raise error
     | Witnessed(verdicts,proof)->None,Some (`Verdicts(verdicts,proof))
     | Deadlock_found(transitions,markings)->None,Some (`Deadlock(transitions,markings)) in
   Hashtbl.clear closed_checkpoint;
   reached_checkpoint:=None;
   let solved=Unix.gettimeofday() in
   Option.iter(fun p->S.Diagnostics.sample_bfs_profile p solved)profile;
   Option.iter(fun sample->sample ~force:true (S.Diagnostics.rounds model))image_cache_profile;
   let native_solve=match native_start with
     | Some before->native_phase before (Robdds.C68MT.stats())
     | None->`Null in
   let exploration=S.Diagnostics.metrics_json model in
   let deadlock_states=lazy(S.Image.deadlocks ~check model (Option.get reached)) in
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
       deadlock_trace transitions markings);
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
     deadlock_verdict (fun()->S.Witness.witness ~check model ~reached ~target:(Lazy.force deadlock_states))
   | "OneSafe" | "StableMarking" | "QuasiLiveness" | "Liveness" as exam->
     if exam="StableMarking" then progress "properties" (Some "stable_marking_reachable_set");
     let verdict=match generic_formula with
     | Some formula->
       Property.validate net formula;
       if exam="StableMarking" then begin
         (* A colored place is stable when its total is invariant.
            Each disjunct produced by the importer is a top-level AG. *)
         let rec holds = function
           | Property.Or formulas->List.exists holds formulas
           | formula->P.holds_initial ~check model reached formula in
         holds formula
       end else P.holds_initial ~check model reached formula
     | None->match exam with
     | "OneSafe" ->
       let certified=match S.Model.reduction model with
         | Some reduction->Reduction.certified reduction
         | None->Array.make (Array.length net.places) false in
       let bounds=S.Model.bounds model in
       Array.find_mapi(fun i _->
         check();
         if not(Option.fold ~none:false ~some:(fun q->q.Population.population_places.(i))population)
         && not(certified.(i) && Z.leq bounds.(i) Z.one)
         && B.(not(equals f (reached &&& not'(S.Arithmetic.bits_le (S.Model.token_bits model i) Z.one))))
         then Some () else None) net.places=None
     | "StableMarking" ->Array.find_mapi(fun i (p:Petri.place)->
       check();
       if B.equals reached B.(reached &&& S.Model.token_value model i p.initial)
       then Some () else None)net.places<>None
     | "Liveness"->P.all_liveness_targets ~check model reached
         (List.map(fun id->[id])(Option.value ~default:(Array.to_list(Array.map(fun (tr:Petri.transition)->tr.id)net.transitions))
           liveness_targets))
     | _ ->Array.for_all(fun (tr:Petri.transition)->
       P.holds_initial ~check model reached (Property.EF(Property.Fireable[tr.id]))) net.transitions in
     [exam,`Bool verdict]
   | "LTLCardinality" | "LTLFireability" ->
     let path=match properties with None->fail Invalid_input "--properties is required" | Some p->p in
     let ltl_progress step=progress "properties" (Some step) in
     let queries=Property.load_ltl path in
     let ids=List.map(fun(p:Property.t)->p.id)queries in
     let initial_skip=List.map fst !early_ltl in
     let answers=Hashtbl.create (List.length ids) and traces=Hashtbl.create 4 in
     let observe (id,value)=match value with
       | `Bool _ when List.mem id ids && not(List.mem id initial_skip)->Hashtbl.replace answers id value
       | _->() in
     let pending ()=List.exists(fun id->not(List.mem id initial_skip || Hashtbl.mem answers id))ids in
     (* Keep the prepared encoding and its roots together across local slices.
        A feedback-driven preparation unwinds this context before resuming. *)
     let forward= !ltl_forward_state in
     let exception Forward_complete of B.t in
     let disabled=ref false in
     let report outcome state=
       let counters=Forward.counters state in
       ltl_forward_details:=["budget_seconds",`Float forward_budget;"status",`String outcome;
         "slices",`Int counters.slices;"resumes",`Int counters.resumes;
         "seconds",`Float counters.seconds;"complete",`Bool(outcome="complete");
         "disabled",`Bool !disabled;"retained_verdicts",`Int(Hashtbl.length answers);
         "slice_events",`List(List.rev !forward_slice_history)];
       write_ltl_run_profile ();
       Option.iter(fun emit->emit ["forward_reachability",`Assoc !ltl_forward_details;
         "forward_slice_events",`List(List.rev !forward_slice_history)])ltl_profile;
       progress ~details:["forward_reachability",`Assoc !ltl_forward_details]
         "properties" (Some("ltl_forward_"^outcome)) in
     let release_forward ()=
       Option.iter(fun state->Forward.disable state;disabled:=true;report "memory_release" state)forward;
       reclaim() in
     let after_pass ()=match forward with
       | Some state when not !disabled && pending()->
         check_ltl();
         let counters=Forward.counters state in
         let remaining=max 0. (start+.config.timeout-.Unix.gettimeofday()) in
         let seconds=Ltl_reachability.next_slice ~budget:forward_budget
           ~spent:counters.seconds ~slices:counters.slices ~remaining in
         if seconds>0.001 then begin
           report "slice" state;
           match run_forward_slice ~check ~seconds ~memory:(max 1 (memory/2)) ~reclaim state with
           | Forward.Pending when (Forward.counters state).seconds>=forward_budget->
             Forward.disable state;disabled:=true;reclaim();report "budget_exhausted" state
           | Forward.Pending->report "deferred" state
           | Forward.Disabled->disabled:=true;report "memory_release" state
           | Forward.Complete root->
             ltl_on_the_fly:=false;ltl_final_root:=Some root;report "complete" state;
             raise(Forward_complete root)
         end else if Forward.release_incomplete state then begin
           disabled:=true;reclaim();report "budget_exhausted" state
         end
       | _->() in
     let solve ~on_the_fly domain=
       let temporal_started=Unix.gettimeofday() in
       let native_before=if native then Some(Robdds.C68MT.stats()) else None in
       temporal_baseline:=native_before;
       let status=ref "running" in
       let finish ()=
         let elapsed=Unix.gettimeofday()-.temporal_started in
         let fields=["status",`String !status;"elapsed_seconds",`Float elapsed] in
         let fields=match native_before with
           | None->fields
           | Some before->fields @ ["native_delta",native_phase before (Robdds.C68MT.stats())] in
         temporal_window:=`Assoc fields;
         temporal_history:= !temporal_window::!temporal_history;
         temporal_baseline:=None;
         write_ltl_run_profile () in
       temporal_window:=`Assoc["status",`String "running";"on_the_fly",`Bool on_the_fly;
         "started_elapsed_seconds",`Float(temporal_started-.start)];
       write_ltl_run_profile ();
       Fun.protect ~finally:finish (fun()->
         try
           let result=Temporal.solve ~check:check_ltl ~progress:ltl_progress ?profile:ltl_profile ?population
             ~on_counterexample:(fun id witness->Hashtbl.replace traces id witness)
             ~automatic:early_enabled ~deadline:(start+.config.timeout)
             ~reclaim:release_forward ~with_operation_check:B.with_native_operation_check
             ?and_exists_bounded ~memory_status:(fun ()->sample_memory ~force:true ();memory_status ())
             ~on_the_fly ~skip:(initial_skip @ List.of_seq(Hashtbl.to_seq_keys answers)) model domain path in
           status:="returned";result
         with exn->
           status:=(match exn with
             | Robdds.C68MT.Deadline_exceeded | Error(Timeout,_) | Adaptive_error(Timeout,_,_)->"timeout"
             | Out_of_memory | Error(Out_of_memory,_) | Adaptive_error(Out_of_memory,_,_)->"memory"
             | Forward_complete _->"forward_complete"
             | _->"raised");
           raise exn) in
     let verdicts,diagnostics=Progress.with_additional_verdict_observer observe (fun()->
       try Property_schedule.with_additional_pass_observer after_pass (fun()->
         solve ~on_the_fly:!ltl_on_the_fly reached)
       with Forward_complete root->solve ~on_the_fly:false root) in
     List.iter(fun(id,value)->Hashtbl.replace answers id value)verdicts;
     let verdicts=List.filter_map(fun id->Option.map(fun value->id,value)(Hashtbl.find_opt answers id))ids in
     let diagnostics=match diagnostics with
       | `Assoc fields->
         (match List.assoc_opt "counterexamples" fields with
          | Some(`Assoc witnesses)->List.iter(fun(id,witness)->Hashtbl.replace traces id witness)witnesses
          | _->());
         `Assoc(["verdicts",`Assoc verdicts;
           "counterexamples",`Assoc(List.of_seq(Hashtbl.to_seq traces));
           "forward_reachability",`Assoc !ltl_forward_details] @
           List.filter(fun(key,_)->not(List.mem key ["verdicts";"counterexamples"]))fields)
       | value->value in
     ltl_diagnostics:=diagnostics;List.rev_append !early_ltl verdicts
   | "UpperBounds" ->
     let queries=Lazy.force bound_queries in
     let unresolved=List.filter(fun (id,_)->not(List.mem_assoc id bound_witnesses))queries in
     let computed=P.upper_bounds ~on_result:publish_bound ~check model reached unresolved in
     (if bound_witnesses=[] then computed else
        List.map(fun (id,_)->id,match List.assoc_opt id bound_witnesses with
          | Some(bound,_)->bound
          | None->List.assoc id computed)queries)
     |> List.map(fun (id,bound)->id,`String(Z.to_string bound))
   | "CTLCardinality" | "CTLFireability" | "ReachabilityCardinality" | "ReachabilityFireability" ->
     List.map(fun (p:Property.t)->
       let answer=match exact_transfer_domain,Property.cardinality_witness p.formula with
         | Some _,Some(target,when_reachable)->
           if B.equals B.f (P.evaluate ~check model reached target) then not when_reachable
           else when_reachable
         | _->P.holds_initial ~check model reached p.formula in
       Property_result.publish (p.id,`Bool answer)) (Lazy.force reachability_properties)
     | exam->fail Unsupported ("exam "^exam^"; verified conversion/product unavailable") in
   let verdicts=verdicts |> List.map Property_result.of_verdict |> Property_result.to_verdicts in
   List.iter Progress.verdict verdicts;
   let reached=match !ltl_final_root with Some root->Some root|None->reached in
   let ltl_on_the_fly= !ltl_on_the_fly in
   let exploration=if !ltl_forward_details=[] then exploration else S.Diagnostics.metrics_json model in
   let count_start=Unix.gettimeofday() in
   let weighted_count=if config.exam<>"StateSpace" && not config.diagnostics then None else Option.bind population (fun quotient->
     if not quotient.Population.countable then None else Some(
     let module Count=Population.Count(B) in
     let coordinate place n=S.Model.token_value model place (Z.of_int n) in
     Count.create ~check quotient ~coordinate
       ~count:(fun set->Z.of_string(B.count_exact (S.Model.vars model) set)))
   ) in
   let reached_for_count=if (config.exam<>"StateSpace" && not config.diagnostics) || ltl_on_the_fly ||
     Option.fold ~none:false ~some:(fun quotient->not quotient.Population.countable) population
     then None else reached in
   let state_space_metrics reached =
     let metric_done name value=
       Progress.exact_metric name (`String(Z.to_string value));
       value in
     let metric_max bits upper =
       let lo=ref Z.zero and hi=ref upper in
       while Z.lt !lo !hi do
         check();
         let mid=Z.div (Z.add !lo !hi) (Z.of_int 2) |> Z.succ in
         let at_least= B.not' (S.Arithmetic.bits_le bits (Z.pred mid)) in
         if B.equals B.(reached &&& at_least) B.f then hi:=Z.pred mid else lo:=mid
       done; !lo in
     progress "count_exact" (Some "max_token_in_place");
     let place_bits=Array.mapi(fun i _->S.Model.token_bits model i)net.places in
     let max_in_place=match Hashtbl.find_opt state_space_proofs "max_token_in_place" with
       | Some value->value
       | None->Array.mapi(fun i bits->
           metric_max bits (S.Model.bounds model).(i))place_bits
         |> Array.fold_left Z.max Z.zero |> metric_done "max_token_in_place" in
     progress "count_exact" (Some "transitions");
     let guards=Hashtbl.create 128 in
     Array.iter(fun (tr:Petri.transition)->
       check();
       let count=Option.value ~default:0 (Hashtbl.find_opt guards tr.pre) in
       Hashtbl.replace guards tr.pre (count+1)
     )net.transitions;
     let transition_count=Hashtbl.fold(fun guard multiplicity total->
       check();
       let enabled=List.map(fun (place,needed)->
         B.not'(S.Arithmetic.bits_le place_bits.(place) (Z.pred needed)))guard in
       let markings=B.(reached &&& S.Arithmetic.all enabled) in
       let count=match weighted_count with
         | None->Z.of_string(B.count_exact (S.Model.vars model) markings)
         | Some count->count markings in
       Z.add total (Z.mul count (Z.of_int multiplicity)))guards Z.zero |> metric_done "transitions" in
     progress "count_exact" (Some "max_token_per_marking");
     let places=Array.to_list(Array.map(fun (place:Petri.place)->place.id)net.places) in
     let max_per_marking=match Hashtbl.find_opt state_space_proofs "max_token_per_marking" with
       | Some value->value
       | None->
         let attained=Option.bind (S.Model.reduction model) (Reduction.attained_initial_total ~check net) in
         (match attained with
          | Some value->metric_done "max_token_per_marking" value
          | None->match P.upper_bounds ~check model reached ["max_token_per_marking",places] with
          | [_,value]->metric_done "max_token_per_marking" value
          | _->assert false) in
     (transition_count,max_per_marking,max_in_place) in
   let states,counting,counted,space_metrics=match reached_for_count with
     | None->`Null,`Null,count_start,None
     | Some reached->
       progress "count_exact"(Some "states");
       let states=match weighted_count with
         | None->B.count_exact (S.Model.vars model) reached
         | Some count->Z.to_string(count reached) in
       if config.exam="StateSpace" then Progress.exact_metric "states" (`String states);
       check();let states_counted=Unix.gettimeofday() in
       let state_space_metrics=if config.exam="StateSpace" then Some(state_space_metrics reached)
         else None in
       let counted=Unix.gettimeofday() in
       `String states,
       `Assoc["states",`Float(states_counted-.count_start);
         "state_space_metrics",`Float(counted-.states_counted)],
       counted,state_space_metrics in
   let nodes_started=Unix.gettimeofday() in
   let nodes=match reached_for_count with
     | Some reached when config.diagnostics->`Int(B.count_nodes reached)
     | _->`Null in
   let nodes_seconds=Unix.gettimeofday()-.nodes_started in
   let deadlocks=match reached_for_count with
     | Some reached when config.diagnostics->
       let deadlocks=S.Image.deadlocks ~check model reached in
       `String(match weighted_count with
         | None->B.count_exact (S.Model.vars model) deadlocks
         | Some count->Z.to_string(count deadlocks))
     | _->`Null in
   progress "diagnostics" None;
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
   let proof=match early,exact_transfer_domain with
     | Some (`Verdicts(_,Some proof)),_->["proof",proof]
     | _,Some(_,total)->["proof",`Assoc["kind",`String "exact_unit_transfer_domain";
         "conserved_tokens",`String(Z.to_string total);"places",`Int(Array.length net.places)]]
     | _->[] in
   let state_space_fields=match space_metrics with
     | None->[]
     | Some(transitions,max_per_marking,max_in_place)->[
       "transitions",`String(Z.to_string transitions);
       "max_token_per_marking",`String(Z.to_string max_per_marking);
       "max_token_in_place",`String(Z.to_string max_in_place)] in
   with_history (`Assoc(selection @ proof @ table_details () @ !resume_details @ ["implementation",`String(Config.backend_name backend);"states",states] @ state_space_fields @ ["verdicts",`Assoc verdicts;
     "liveness_target_orbits",(match liveness_targets with
       | None->`Null
       | Some targets->`Assoc["total_transitions",`Int(Array.length net.transitions);
           "checked_representatives",`Int(List.length targets);
           "transition_ids",`List(List.map(fun id->`String id)targets)]);
     "reachability_complete",`Bool(Option.is_some reached && not ltl_on_the_fly);
     "trace",!trace;
     "ltl",!ltl_diagnostics;
     "converter_lock_sha256",(if Sys.file_exists "data_mcc/converters.json" then `String(Hash.sha "data_mcc/converters.json") else `Null);
     "variables",`Int (S.Model.required_variables model);"state_variables",`Int(List.length (S.Model.vars model));
     "counting",counting;
     "preparation",`Assoc(List.map(fun(name,seconds)->name,`Float seconds)(S.Diagnostics.preparation_timings model));
     "exploration",exploration;"symbolic_total",S.Diagnostics.metrics_json model;
     "reduction",(match S.Model.reduction model with None->`Null | Some r->
       Reduction.to_json ~required:(Z.of_int (S.Model.required_variables model)) ~capacity:(Config.variable_capacity backend) net r);
     "deadlocks",deadlocks;
     "nodes",nodes;
     "nodes_source",(if nodes=`Null then `Null else `String "count_nodes");
     "native_stats",native_stats;"native_solve",native_solve;
     "native_peak_bytes",native_peak;
     "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(prepared-.parsed);"solve",`Float(max 0.(solved-.prepared-.(S.Diagnostics.node_seconds model)));"properties",`Float(max 0. (count_start-.solved-. !diagnostics_seconds));"diagnostics",`Float(!diagnostics_seconds+.(S.Diagnostics.node_seconds model)+.finished-.counted-.nodes_seconds);"count_nodes",`Float nodes_seconds;"count_exact",`Float(counted-.count_start)]]))
end
