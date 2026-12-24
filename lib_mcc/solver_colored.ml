open Status
open Solver_common
open Solver_serialization
open Solver_inspection
open Solver_backend_types
let colored_upper_bounds ~(run_pt:pt_entry) ?native_unfolder ~start ~check ~properties path (config:Config.t) =
 let progress=Progress.create ~started:start () in
 let known=ref [] in
 let record id maximum =
   known:=(id,maximum)::List.remove_assoc id !known;
   Progress.verdict (id,`String(Z.to_string maximum)) in
 let report_fallback reason =
   let details=["colored_fallback",`String reason;"certified_bounds",`Int(List.length !known)] in
   Progress.write "colored-fallback.json" (`Assoc details);
   progress ~details "prepare" (Some "colored_fallback") in
 let run_unfold ~factor_reads =
   check();
   let remaining={config with timeout=config.timeout-.(Unix.gettimeofday()-.start)} in
   let empty_places=if !known=[] then [] else
     Property.bounds properties |> List.concat_map(fun (id,places)->
       if List.assoc_opt id !known=Some Z.zero then places else []) |> List.sort_uniq String.compare in
   Import.with_pt ?native_unfolder ~factor_reads ~empty_places path (Some properties) remaining
     (fun model properties generic_formula->
       let solve properties=run_pt ?properties ?generic_formula ~parse_step:"converted_pnml" ~start model config in
       if !known=[] then solve properties else
       let queries=Property.bounds (Option.get properties) in
       let pending=List.filter(fun (id,_)->not(List.mem_assoc id !known))queries in
       let filtered=Filename.temp_file "mcc-remaining-bounds" ".xml" in
       Fun.protect ~finally:(fun()->Sys.remove filtered)(fun()->
         Out_channel.with_open_text filtered (fun output->
           output_string output "<property-set>";
           List.iter(fun (id,places)->
             Printf.fprintf output "<property><id>%s</id><formula><place-bound>" (xml_escape id);
             List.iter(fun id->Printf.fprintf output "<place>%s</place>" (xml_escape id))places;
             output_string output "</place-bound></formula></property>")pending;
           output_string output "</property-set>");
         let result=if pending=[] then Colored_input.property_result ~start "colored_upper_bound_witnesses" []
           else solve (Some filtered) in
         match result with
         | `Assoc fields->
           let verdicts=match List.assoc "verdicts" fields with `Assoc values->values | _->assert false in
           let merged=List.map(fun (id,_)->id,match List.assoc_opt id !known with
             | Some n->`String(Z.to_string n) | None->List.assoc id verdicts)queries in
           `Assoc(("verdicts",`Assoc merged)::List.remove_assoc "verdicts" fields)
         | _->result)) in
 let parametric () =
   let deadline=Unix.gettimeofday()+.min 120. (config.timeout*.0.25) in
   let check_parametric () =
     check();
     if config.colored_engine="auto" && Unix.gettimeofday()>=deadline then
       raise Colored_parametric_symbolic.Budget in
   let original=Colored_input.load ~check:check_parametric path in
   let lookup=Colored_input.place_lookup original in
   let queries=Property.bounds properties |> List.map(fun (id,places)->id,List.map lookup places) in
   let plan=Colored_pnml.Parametric.unfold ~check:check_parametric ~factor_reads:true original in
   let model=plan.model in
   let aggregate=try Colored_input.aggregate ~check:check_parametric model (Colored_pnml.Simulation.initial model)
     with Colored_input.Probe_expired ->
       raise(Colored_parametric_symbolic.Unsupported "binding-dependent aggregate arc weights") in
   let memory=Config.memory_bytes config.memory / 4 * 3 in
   let report ~details step=
     let details=("factorized_templates",`Int(List.length plan.factors))::details in
     Progress.write "colored-parametric.json" (`Assoc(("step",`String step)::details));
     progress ~details "solve" (Some step) in
   let admit ~bits ~partitions =
     if config.colored_engine="auto" then begin
       let capacity=Config.variable_capacity Config.C68mt in
       let places=Array.fold_left(fun n (place:Colored_pnml.Model.place)->
         Z.add n (Z.of_int place.sort.size))Z.zero model.places in
       let enough_memory=Config.memory_bytes config.memory>=Config.memory_bytes "12GiB" in
       (* Small P/T layouts are candidates for the native backend. Keep the
          compact colored path for tiny plans and tighter memory budgets. *)
       if enough_memory && bits>capacity/4 && Z.gt partitions (Z.of_int 64)
          && Z.leq places (Z.of_int capacity) then
         raise(Colored_parametric_symbolic.Unsupported "small P/T footprint favors factored unfolding")
     end in
   Unix.putenv "ROBDD_C68MT_MEMORY_LIMIT" (string_of_int memory);
   let module Native=Robdds.C68MT.Make(struct let workers=config.workers let segments=64 end)(Symbolic.V) in
   let module Parametric=Colored_parametric_symbolic.Make(Native) in
   let values,details=Parametric.solve ~admit ~check:check_parametric ~memory ~progress:report
     ~on_bound:record ~known:!known model aggregate queries in
   let verdicts=List.map(fun (id,_)->id,`String(Z.to_string(List.assoc id values)))queries in
   match Colored_input.property_result ~start "colored_parametric_robdd" verdicts with
   | `Assoc fields->`Assoc(("colored_plan",`Assoc details)::fields)
   | result->result in
 match config.colored_engine with
 | "unfold" -> run_unfold ~factor_reads:false
 | "factored-unfold" -> run_unfold ~factor_reads:true
 | "parametric" ->
   (try parametric () with Colored_parametric_symbolic.Unsupported message->fail Unsupported message)
 | _ ->
   progress "properties" (Some "colored_upper_bound_witnesses");
   match Colored_input.upper_bounds ~on_answer:record ~start ~check ~properties path config with
   | Some result->result
   | None->
     let orbit_bounds =
       try
         let model=Colored_input.load ~check path in
         let queries=Property.bounds properties in
         let open_queries=List.filter(fun (id,_)->not(List.mem_assoc id !known))queries in
         if open_queries=[] then None else
         let now=Unix.gettimeofday() in
         let deadline=now+.min 40. (max 0. (start+.config.timeout-.now)*.0.08) in
         let report ~details step=
           Progress.write "colored-orbits.json" (`Assoc(("step",`String step)::details));
           progress ~details "properties" (Some("colored_orbits_"^step)) in
         Option.map(fun maxima->
           List.iter(fun (id,value)->record id value)maxima;
           let verdicts=List.map(fun (id,_)->id,`String(Z.to_string(List.assoc id !known)))queries in
           Colored_input.property_result ~start "colored_permutation_quotient" verdicts)
           (Colored_orbits.upper_bounds ~check ~deadline ~progress:report model open_queries)
       with Colored_pnml.Model.Unsupported _ | Error(Unsupported,_)->None in
     match orbit_bounds with
     | Some result->result
     | None->
     try parametric () with
     | (Colored_parametric_symbolic.Unsupported _ | Colored_pnml.Model.Unsupported _
        | Colored_parametric_symbolic.Budget | Out_of_memory) as failure ->
       let reason=match failure with
         | Colored_parametric_symbolic.Unsupported message | Colored_pnml.Model.Unsupported message->message
         | Colored_parametric_symbolic.Budget->"parametric time budget"
         | Out_of_memory->"parametric memory budget"
         | _->assert false in
       Gc.full_major();
       report_fallback reason;
       match run_unfold ~factor_reads:true with
       | `Assoc fields->`Assoc(("colored_fallback",`String reason)::fields)
       | result->result

let colored_symbolic_liveness ~start ~parsed ~check
    ~(progress : ?details:(string * Yojson.Safe.t) list -> string -> string option -> unit)
    (config:Config.t) model =
 let deadline=Unix.gettimeofday()+.min 120. (config.timeout*.0.25) in
 let check_probe () =
   check();
   if Unix.gettimeofday()>=deadline then raise Colored_parametric_symbolic.Budget in
 let memory=Config.memory_bytes config.memory / 4 * 3 in
 Unix.putenv "ROBDD_C68MT_MEMORY_LIMIT" (string_of_int memory);
 let module Native=Robdds.C68MT.Make(struct let workers=config.workers let segments=64 end)(Symbolic.V) in
 let module Parametric=Colored_parametric_symbolic.Make(Native) in
 let selection=["implementation",`String "colored_parametric_robdd";
   "reason",`String "colored_parametric_liveness"] in
 try
   let initial=Colored_pnml.Simulation.initial model in
   let aggregate=Colored_input.aggregate ~check:check_probe model initial in
   let report ~details step=progress ~details "solve" (Some step) in
   let non_live,details=Parametric.liveness ~check:check_probe
     ~memory ~progress:report model aggregate in
   let verdict="Liveness",`Bool(Option.is_none non_live) in
   let proof=`Assoc["kind",`String "colored_template_reachable_preimages";
     "non_live_transition",Option.fold ~none:`Null ~some:(fun id->`String id)non_live] in
   Progress.verdict verdict;
   Progress.write "auto-strategy-history.json" (`List[`Assoc(selection @ details)]);
   progress ~details:["proof",proof] "properties" (Some "colored_parametric_liveness_complete");
   Some(`Assoc(selection @ details @ [
     "auto_strategy",`Assoc(selection @ details);"proof",proof;
     "states",`Null;"deadlocks",`Null;"nodes",`Null;"trace",`Null;
     "reachability_complete",`Bool true;"verdicts",`Assoc[verdict];
     "timings",`Assoc["parse",`Float(parsed-.start);
       "solve",`Float(Unix.gettimeofday()-.parsed);"count_exact",`Float 0.]]))
 with (Colored_parametric_symbolic.Unsupported _ | Colored_pnml.Model.Unsupported _
      | Colored_input.Probe_expired | Colored_parametric_symbolic.Budget
      | Out_of_memory) as failure ->
   let reason=match failure with
     | Colored_parametric_symbolic.Unsupported message | Colored_pnml.Model.Unsupported message->message
     | Colored_input.Probe_expired->"binding-dependent aggregate arc weights"
     | Colored_parametric_symbolic.Budget->"parametric time budget"
     | Out_of_memory->"parametric memory budget"
     | _->assert false in
   Gc.full_major();
   Progress.write "auto-strategy-history.json"
     (`List[`Assoc(selection @ ["fallback",`String reason])]);
   None

let run ~(run_pt:pt_entry) ~(run_pt_with_fallback:pt_runner) ?native_unfolder ?properties path config =
 let start=Unix.gettimeofday() in
 let colored_liveness=if config.Config.auto_strat && config.exam="Liveness"
      && config.bounds="certified" && not config.diagnostics then begin
   let progress=Progress.create ~started:start () in
   let check()=if Unix.gettimeofday()-.start>config.Config.timeout then
       fail Timeout "solver wall time exceeded" in
   try
     progress "prepare" (Some "colored_symmetry_detection");
     let model=Colored_input.load ~check path in
     let parsed=Unix.gettimeofday() in
     let proof=match Colored_resource_liveness.prove_reset_pairs ~check
         ~timeout:(min 2. (config.timeout*.0.05)) model with
       | Some _ as proof->proof
       | None->Colored_resource_liveness.prove ~check model in
     match proof with
     | None->
       let region_deadline=Unix.gettimeofday()+.min 3. (config.timeout*.0.025) in
       (match Colored_optimization.liveness_region ~check ~deadline:region_deadline model with
       | Some proof->
         let verdict="Liveness",`Bool false in
         Progress.verdict verdict;
         progress ~details:["proof",proof] "properties" (Some "colored_closed_liveness_region");
         let open Yojson.Safe.Util in
         let result=Colored_input.property_result ~start "colored_closed_liveness_region" [verdict] in
         Some(`Assoc(("proof",proof)::List.remove_assoc "proof" (to_assoc result)))
       | None->
       let deadline=Unix.gettimeofday()+.min 120. (config.timeout*.0.25) in
       let check_quotient () =
         check();
         if Unix.gettimeofday()>=deadline then raise Colored_parametric_symbolic.Budget in
       let quotient=try Colored_liveness.solve ~start ~parsed ~check:check_quotient ~progress
           ~memory_bytes:(Config.memory_bytes config.memory) model
         with Colored_parametric_symbolic.Budget->None
           | Out_of_memory->Gc.full_major();None in
       (match quotient with Some _ as result->result
        | None->
          match colored_symbolic_liveness ~start ~parsed ~check ~progress config model with
          | Some _ as result->result
          | None->
            let exact=Colored_optimization.exact_graph ~check ~count:false
              ~deadline:(Unix.gettimeofday()+.min 12. (config.timeout*.0.05)) model in
            Option.map(fun answer->
              let verdict="Liveness",`Bool answer in
              Progress.verdict verdict;
              Colored_input.property_result ~start "colored_closed_liveness_graph" [verdict])
              (Option.bind exact (fun graph->graph.Colored_optimization.liveness))))
     | Some proof->
       let verdict="Liveness",`Bool true in
       Progress.verdict verdict;
       progress ~details:["proof",proof] "properties" (Some "colored_resource_liveness");
       Some(`Assoc["implementation",`String "colored_resource_liveness";"proof",proof;
         "states",`Null;"deadlocks",`Null;"nodes",`Null;"trace",`Null;
         "variables",`Int 0;"reachability_complete",`Bool false;"verdicts",`Assoc[verdict];
         "timings",`Assoc["parse",`Float(parsed-.start);
           "properties",`Float(Unix.gettimeofday()-.parsed)]])
   with
   | Colored_pnml.Model.Unsupported _
   | Error((Unsupported | Invalid_input),_)->None
 end else None in
 match colored_liveness with
 | Some result->result
 | None->
 let checked_colored_ctl=
   let exception Expired in
   let deadline=Unix.gettimeofday()+.min 180. (config.Config.timeout*.0.1) in
   let check ()=
     let now=Unix.gettimeofday() in
     if now>=start+.config.timeout then fail Timeout "solver wall time exceeded";
     if now>=deadline then raise Expired in
   let progress=Progress.create ~started:start () in
   let report status fields=
     let fields=("status",`String status)::fields in
     Progress.write "paired-colored-ctl-certificate.json" (`Assoc fields);
     progress ~details:fields "prepare" (Some "verify_paired_colored_unfolding") in
   try prepare_checked_colored_ctl ~check ~report path properties config
   with Expired->report "budget" [];None in
 match checked_colored_ctl with
 | Some(plan,queries)->
   Gc.full_major();
   let check ()=if Unix.gettimeofday()>=start+.config.timeout then fail Timeout "solver wall time exceeded" in
   Colored_solve.run_unfolded_ctl ~start ~check config plan queries
 | None->
 let paired_colored =
   if config.Config.auto_strat && not(List.mem config.exam ["StateSpace";"CTLFireability"])
      && Colored_solve.eligible config then
     match paired_colored_model path,properties with
     | Some model,Some properties->
       Option.bind (replace_pt_variant properties) (fun colored_properties->
         if Sys.file_exists colored_properties then Some(model,Some colored_properties) else None)
     | _->None
   else None in
 match paired_colored with
 | Some(model,colored_properties)->
   let check()=if Unix.gettimeofday()-.start>config.Config.timeout then fail Timeout "solver wall time exceeded" in
   let colored_fallback remaining_ids rejected =
     let equivalence=if config.exam="StateSpace" then catalogue_equivalence path model else None in
     if config.exam="StateSpace" && Option.is_none equivalence then raise rejected;
     let progress=Progress.create ~started:start () in
     let details=match equivalence with None->[] | Some proof->["conversion",proof] in
     progress ~details "parse" (Some "paired_colored_model");
     check();
     let parsed=Unix.gettimeofday() in
     progress ~details "prepare" (Some "colored_slot_projection");
     let result=match Colored_slots.compile ~check model with
     | Some plan->
       let solve properties=Colored_solve.run ~start ~parsed ~check ?properties config plan in
       (match remaining_ids,colored_properties with
        | Some ids,Some path->
          let formulas=Property.load path |> List.filter(fun (p:Property.t)->List.mem p.id ids) in
          if List.length formulas<>List.length ids then raise rejected;
          with_request_properties formulas (fun path->solve (Some path))
        | _->solve colored_properties)
     | None when config.exam="StateSpace"->
       (match Colored_input.direct ~check model config with
        | Some plan->Colored_input.run_direct ~start ~check config plan
        | None->raise rejected)
     | None->raise rejected in
     match equivalence,result with
     | Some proof,`Assoc fields->`Assoc(("conversion",proof)::fields)
     | _->result in
   run_pt_with_fallback ?properties ~start ?ltl_executable:native_unfolder ~variable_fallback:colored_fallback path config
 | None->
 try run_pt_with_fallback ?properties ~start ?ltl_executable:native_unfolder path config with
 | Error(Unsupported,message) when String.starts_with ~prefix:"colored or unknown net type" message ->
   let parsed=Unix.gettimeofday() in
   let check ()=if Unix.gettimeofday()-.start>config.Config.timeout then fail Timeout "solver wall time exceeded" in
   if config.exam="UpperBounds" && (config.colored_engine<>"auto" ||
       (config.auto_strat && config.bounds="certified" && not config.diagnostics)) then
     colored_upper_bounds ~run_pt ?native_unfolder ~start ~check
       ~properties:(match properties with Some path->path | None->fail Invalid_input "--properties is required")
       path config
   else
   match if initial_onesafe_eligible config then Colored_input.initial_unsafe_place ~check path else None with
   | Some witness->
     let parsed=Unix.gettimeofday() in
     let progress=Progress.create ~started:start () in
     initial_unsafe_result ~start ~parsed ~check ~progress config witness
   | None->
   let progress=Progress.create ~started:start () in
   let optimized=
     if config.auto_strat && config.bounds="certified" && not config.diagnostics
        && List.mem config.exam ["ReachabilityCardinality";"ReachabilityFireability";"CTLCardinality";"CTLFireability"] then
       Option.bind properties (fun properties->
         let model=try Some(Colored_input.load ~check path) with
           | Colored_pnml.Model.Unsupported _ | Status.Error((Unsupported|Invalid_input),_)->None in
         Option.map(fun (model:Colored_pnml.Model.t)->
           let queries=Property.load properties in
           let identifiers=Petri.{
             places=Array.map(fun (p:Colored_pnml.Model.place)->{id=p.id;initial=Z.zero})model.places;
             transitions=Array.map(fun (e:Colored_pnml.Model.event)->Arcs.transition e.id [] [])model.events;
             metadata=[]} in
           let validate=Property.validator identifiers in
           List.iter(fun (p:Property.t)->check();validate p.formula)queries;
           let reserve=max 0. (start+.config.timeout-.Unix.gettimeofday())*.0.10 in
           let deadline=Unix.gettimeofday()+.min 45. reserve in
           let prove model queries ~on_answer ~on_absence ~on_witness =
             match config.exam with
             | "ReachabilityCardinality"->
               progress "properties" (Some "colored_cardinality_state_equation");
               ignore(Colored_input.cardinality ~on_answer ~on_absence ~on_witness ~start ~check ~queries model config)
             | "ReachabilityFireability"->
               progress "properties" (Some "colored_fireability_witnesses");
               ignore(Colored_input.fireability ~on_answer ~on_witness ~start ~check ~queries model config)
             | "CTLCardinality" | "CTLFireability"->
               let now=Unix.gettimeofday() in
               let until=min deadline (now+.min 18. (max 0. (start+.config.timeout-.now)*.0.06)) in
               progress "properties" (Some "colored_ctl_quotient");
               Colored_ctl_symmetry.prove ~check ~deadline:until model queries (fun id answer states->
                 progress ~details:["orbits",`Int states;"verdict",`Bool answer] "properties" (Some id);
                 on_answer id (`Bool answer))
             | _->() in
           let result=Colored_optimization.run ~check
             ~available:(fun()->Unix.gettimeofday()<deadline) ~deadline
             ~structural:(config.reduction="structural") ~progress ~prove model queries in
           queries,result)model)
     else None in
   let solve ?(dead_events=[]) ?(empty_places=[]) properties =
     let dead_events=
       if optimized=None && config.auto_strat && config.reduction="structural"
          && List.mem config.exam ["StateSpace";"ReachabilityDeadlock";"StableMarking";"LTLCardinality";"OneSafe"] then
         let additional=try
           let model=Colored_input.load ~check path in
           Colored_optimization.aggregate_dead_events ~check
             ~deadline:(Unix.gettimeofday()+.min 2. (config.timeout*.0.02)) model
         with Colored_pnml.Model.Unsupported _ | Status.Error(Unsupported,_)->[] in
         if additional<>[] then progress ~details:["disabled_transitions",`Int(List.length additional)]
           "prepare" (Some "colored_aggregate_guards");
         List.sort_uniq String.compare (dead_events@additional)
       else dead_events in
     if config.auto_strat && config.exam="StateSpace" && config.bounds="certified" && not config.diagnostics then begin
       progress "properties" (Some "colored_state_space_maxima");
       (try
          let model=Colored_input.load ~check path in
          let now=Unix.gettimeofday() in
          Colored_input.state_space_maxima ~check
            ~deadline:(now+.min 8. (max 0. (start+.config.timeout-.now)*.0.04))
            ~publish:(fun key value->Progress.exact_metric key (`String(Z.to_string value))) config model
        with Colored_pnml.Model.Unsupported _ | Status.Error(Unsupported,_)->())
     end;
     let slots=if config.auto_strat && config.exam<>"StateSpace" && Colored_solve.eligible config then begin
       progress "prepare" (Some "colored_slot_projection");
       Colored_slots.compile ~check path
     end else None in
     match slots with
     | Some plan->
       let plan=Colored_slots.without_events plan (fun id->List.mem id dead_events) in
       Colored_solve.run ~start ~parsed ~check ?properties config plan
     | None->
       (* The direct functional/packed counters expose only states and deadlocks.
          StateSpace needs all four metrics, supplied by the exact graph or P/T path. *)
       match (if config.exam="StateSpace" then None else Colored_input.direct ~check path config) with
       | Some plan->Colored_input.run_direct ~start ~check config plan
       | None->
         let exact=if config.auto_strat && config.exam="StateSpace" && config.bounds="certified"
           && not config.diagnostics && config.strategy<>"explicit" && config.multispace<>"force" then
           try
             let model=Colored_input.load ~check path in
             Colored_optimization.exact_graph ~check ~count:true
               ~deadline:(Unix.gettimeofday()+.min 12. (config.timeout*.0.05)) model
           with Colored_pnml.Model.Unsupported _ | Status.Error(Unsupported,_)->None
           else None in
         match exact with
         | Some graph->
           let text value=`String(Z.to_string value) in
           let metrics=["states",text graph.states;"transitions",text graph.transitions;"deadlocks",text graph.deadlocks;
             "max_token_in_place",text graph.maximum;"max_token_per_marking",text graph.maximum_sum] in
           List.iter(fun (key,value)->Progress.exact_metric key value)metrics;
           `Assoc(["implementation",`String "colored_weighted_orbit_graph";
             "reachability_complete",`Bool true;"verdicts",`Assoc[];
             "proof",`Assoc["kind",`String "complete_weighted_graph";"orbits",`Int graph.orbits]]
             @ metrics)
         | None->Import.with_pt ?native_unfolder ~dead_events ~empty_places path properties config
           (fun path properties generic_formula->
             run_pt_with_fallback ?properties ?generic_formula ?ltl_executable:native_unfolder
               ~parse_step:"converted_pnml" ~start path config) in
   match optimized with
   | None->solve properties
   | Some(queries,(preparation:Colored_optimization.result))->
     let computed=match preparation.remaining with
       | []->Colored_input.property_result ~start "colored_property_optimization" []
       | _ when preparation.dead_events=[] && preparation.empty_places=[]
                       && preparation.remaining=queries->solve properties
       | remaining->
         with_request_properties remaining (fun path->
           solve ~dead_events:preparation.dead_events ~empty_places:preparation.empty_places (Some path)) in
     let open Yojson.Safe.Util in
     let fields=to_assoc computed in
     let computed=member "verdicts" computed |> to_assoc in
     let verdicts=List.filter_map(fun (p:Property.t)->
       Option.map(fun value->p.id,value)
         (match Hashtbl.find_opt preparation.answers p.id with
          | Some _ as verdict->verdict
          | None->List.assoc_opt p.id computed))queries in
     `Assoc(["verdicts",`Assoc verdicts;
       "colored_verdicts_reused",`Int(Hashtbl.length preparation.answers);
       "colored_dead_events",`List(List.map(fun id->`String id)preparation.dead_events);
       "colored_empty_places",`List(List.map(fun id->`String id)preparation.empty_places)]
       @ List.remove_assoc "verdicts" fields)
