open Status
open Solver_common
open Solver_serialization
open Solver_components
open Solver_backend_types

let solve ~check ~(config:Config.t) ~cooperative_ctl ~early_enabled ~early_ltl ~generic_formula ~net ~net_override
  ~parsed ~path ~(progress:?details:(string * Yojson.Safe.t) list -> string -> string option -> unit)
  ~record_state_space_witness ~start ~variable_fallback ~(run_pt_with_fallback:pt_runner) ?sum_cap
  ?(certified_predicates=[]) ?(state_space_metrics=[]) ?(state_space_evidence=[])
     solved_net certified_bounds properties prefiltered_ids =
 let paired_model=if solved_net==net && net_override=None then paired_colored_model path else None in
 let net=solved_net in
 let short_quasi_liveness=
   config.auto_strat && config.exam="QuasiLiveness" && config.bounds="certified"
   && not config.diagnostics && generic_formula=None && begin
     progress "properties" (Some "short_quasi_liveness_witnesses");
     Explicit.short_quasi_liveness ~check ~timeout:(min 5. (config.timeout*.0.05)) net
   end in
 if short_quasi_liveness then begin
   let verdict="QuasiLiveness",`Bool true in
   Progress.verdict verdict;
   `Assoc["implementation",`String "short_quasi_liveness_witnesses";
     "states",`Null;"deadlocks",`Null;"nodes",`Null;"trace",`Null;
     "variables",`Int 0;"reachability_complete",`Bool false;"verdicts",`Assoc[verdict];
     "proof",`Assoc["kind",`String "bounded_initial_firing_witnesses";
       "maximum_prefix_length",`Int 2;"transitions",`Int(Array.length net.transitions)];
     "timings",`Assoc["parse",`Float(parsed-.start);
       "properties",`Float(Unix.gettimeofday()-.parsed)]]
 end else
 let component_deadlock=config.exam="ReachabilityDeadlock" && config.requests_ast
   && not config.diagnostics && generic_formula=None && (config.auto_strat || config.strategy<>"explicit") in
 let always_enabled=if component_deadlock then Array.find_opt(fun (tr:Petri.transition)->
   check();tr.pre=[] && tr.post=[])net.transitions else None in
 let early_deadlock=if early_enabled && generic_formula=None && config.exam="ReachabilityDeadlock"
     && Option.is_none always_enabled then begin
   progress "properties" (Some "structural_deadlock_proofs");
   let answer=ref None in
   Early_proofs.within ~check ~start config (fun check deadline->
     answer:=match Deadlock_proof.drain_tokens ~check net with
       | Some(firings,markings)->
         let kind="single_input_deadlock_witness" in
         Some(deadlock_result ~implementation:kind ~details:[]
           (`Assoc["kind",`String kind]) (deadlock_trace firings markings) true)
       | None->
         let now=Unix.gettimeofday() in
         let until=now+.(deadline-.now)*.0.5 in
         let check_local ()=check();if Unix.gettimeofday()>=until then raise Early_proofs.Budget in
         let proof=try Deadlock_proof.unit_invariant_cover ~check:check_local net with Early_proofs.Budget->None in
         (match proof with
          | Some proof->Some(deadlock_result ~implementation:"unit_invariant_propagation" ~details:[] proof `Null false)
          | None->Option.map(fun (firings,markings)->
            let kind="directed_deadlock_witness" in
            deadlock_result ~implementation:kind ~details:[] (`Assoc["kind",`String kind])
              (deadlock_trace firings markings) true)(Early_proofs.directed_deadlock ~check net)));
   if Option.is_none !answer then Early_proofs.within ~check ~start config (fun check deadline->
     progress "properties" (Some "deadlock_proofs_before_quotient");
     let reduction=Reduction.analyze ~check net config in
     let proof=match Deadlock_proof.prove ~check net reduction with
       | Some _ as proof->proof
       | None->Deadlock_proof.prove_with_constraints ~check
           ~timeout:(min 2. (max 0. (deadline-.Unix.gettimeofday()))) net reduction in
     let proof,witness=match proof with
       | Some _->proof,None
       | None->
         let now=Unix.gettimeofday() in
         Deadlock_proof.search_state_equation ~check ~deadline:(now+.(deadline-.now)*.0.75) net reduction in
     answer:=match proof,witness with
       | Some proof,_->Some(deadlock_result ~implementation:"certified_deadlock_cover" ~details:[]
           (Deadlock_proof.to_json net proof) `Null false)
       | None,equation_witness->
         let kind,witness=match equation_witness with
           | Some _->"state_equation_deadlock_witness",equation_witness
           | None->"concrete_deadlock_witness",
             Explicit.find_deadlock ~workers:config.workers ~check ~samples:1024 ~steps:192 net in
         Option.map(fun (firings,markings)->
           deadlock_result ~implementation:kind ~details:[] (`Assoc["kind",`String kind])
             (deadlock_trace firings markings) true)witness);
   !answer
 end else None in
 match always_enabled,early_deadlock with
 | Some tr,_->
   let proof=`Assoc["kind",`String "always_enabled_transition";"transition",`String tr.id] in
   progress ~details:["proof",proof] "properties" (Some "always_enabled_transition");
   deadlock_result ~implementation:"always_enabled_transition" ~details:[] proof `Null false
 | None,Some result->result
 | None,None->
 let stable_marking_proof=if config.exam="StableMarking" && generic_formula=None
      && config.bounds="certified" && not config.diagnostics then begin
   let transfers="stable_marking_unit_transfers" in
   progress "prepare" (Some transfers);
   match transfer_stable_marking ~check net with
   | Some(answer,proof)->Some(transfers,answer,proof)
   | None when config.auto_strat->
     let local="stable_marking_local_groups" in
     progress "properties" (Some local);
     let proof=ref None in
     Early_proofs.within ~check ~start config (fun check _->
       proof:=Stable_marking.prove ~check net);
     (match !proof with
     | Some (proof:Stable_marking.proof)->Some (
       local,false,`Assoc["kind",`String local;
         "startup",`List(List.map(fun id->`String id)proof.startup);
         "active_groups",`Int proof.groups;"pairs_explored",`Int proof.pairs;
         "triples_explored",`Int proof.triples;"local_markings_visited",`Int proof.visited;
         "changed_places",`Int(Array.length net.places)])
     | None->
       let evidence=ref None in
       Early_proofs.within ~check ~start config (fun check deadline->
         evidence:=Early_proofs.stable_changes ~check ~deadline net config);
       Option.map(fun witnesses->
         let kind="stable_marking_firing_witnesses" in
         kind,false,`Assoc["kind",`String kind;"witnesses",`List witnesses])!evidence)
   | None->None
 end else None in
 let grid_group=if config.auto_strat && config.bounds="certified" && not config.diagnostics
    && generic_formula=None && Array.length net.places>=256
    && (config.exam="ReachabilityDeadlock" ||
        (config.exam="StateSpace" && config.strategy<>"explicit" && config.multispace<>"force")) then begin
   progress "prepare" (Some "coordinate_symmetry");
   let exception Detection_budget in
   let deadline=Unix.gettimeofday()+.12. in
   let check_detection ()=check();if Unix.gettimeofday()>=deadline then raise Detection_budget in
   try match Grid_symmetry.detect ~check:check_detection ~prefer_axes:(config.exam="StateSpace") net with
   | None when config.exam="StateSpace"->Grid_symmetry.coupled_population ~check:check_detection net
   | group->group
   with Detection_budget->None
 end else None in
 let grid_result,grid_details=match grid_group with
   | None->Grid_symmetry.Incomplete,[]
   | Some group->
     let metrics=Grid_symmetry.metrics () in
     let start_probe=Unix.gettimeofday() in
     progress "solve" (Some "coordinate_orbits");
     let result=Grid_symmetry.explore ~check ~deadline:(start_probe+.10.) ~limit:4096
       ~stop_at_deadlock:(config.exam="ReachabilityDeadlock") metrics group net in
     result,["coordinate_orbits",`Assoc[
       "generators",`Int(List.length group.generators);"group_order",`Int(List.length group.permutations);
       "orbits_discovered",`Int metrics.states;"orbits_examined",`Int metrics.examined;
       "initial_enabled",`Int metrics.initial_enabled;"initial_successor_orbits",`Int metrics.initial_orbits;
       "seconds",`Float(Unix.gettimeofday()-.start_probe);
       "complete",`Bool(match result with Grid_symmetry.Complete _->true | _->false)]] in
 let grid_answer=match grid_result with
   | Grid_symmetry.Incomplete->None
   | Grid_symmetry.Deadlock(path,markings)->
     Some(["deadlock",`Bool true],["states",`Null;"deadlocks",`Null],deadlock_trace path markings,false)
   | Grid_symmetry.Complete counts->
     let text value=`String(Z.to_string value) in
     let metrics=["states",text counts.markings;"deadlocks",text counts.deadlocks] in
     if config.exam="ReachabilityDeadlock" then
       Some(["deadlock",`Bool(Z.sign counts.deadlocks>0)],metrics,`Null,true)
     else
       Some([],metrics @ ["transitions",text counts.firings;
         "max_token_per_marking",text counts.maximum_sum;
         "max_token_in_place",text counts.maximum_place],`Null,true) in
 match stable_marking_proof,grid_answer with
 | Some witness,_->
   stable_marking_proof_result ~start ~parsed ~progress witness
 | None,Some(verdicts,metrics,trace,complete)->
   List.iter Progress.verdict verdicts;
   if config.exam="StateSpace" then
     List.iter(fun (key,value)->Progress.exact_metric key value)metrics;
   `Assoc(grid_details @ metrics @ [
     "implementation",`String "coordinate_orbits";
     "variables",`Null;"nodes",`Null;
     "verdicts",`Assoc verdicts;"trace",trace;"reachability_complete",`Bool complete;
     "timings",`Assoc["parse",`Float(parsed-.start);
       "solve",`Float(Unix.gettimeofday()-.parsed)]])
 | None,None->
 let marking_only=config.requests_ast && config.exam="ReachabilityCardinality" &&
   Option.fold ~none:false ~some:(fun path->
     List.for_all(fun (p:Property.t)->match p.formula with
       | Property.EF predicate | Property.AG predicate -> Property.cardinality_predicate predicate
       | _ -> false)(Property.load path))properties in
 let request_plan = if not config.requests_ast then None else begin
   let dag=Request_ast.create() in
   let submitted=ref 0 in
   let add request=incr submitted;Request_ast.add dag (Request_optimizer.simplify request) in
   let roots=ref [] in
   (match config.exam with
    | "StateSpace" ->
      let states=add(Request_ast.State_count 0)
      and transitions=add(Request_ast.Transition_count 0)
      and max_tokens=add(Request_ast.Maximum(0,Request_ast.Tokens
        (Array.to_list(Array.map(fun (place:Petri.place)->place.id) net.places))))
      in
      let places=Array.to_list(Array.map(fun (place:Petri.place)->
        add(Request_ast.Maximum(0,Request_ast.Tokens [place.id])))net.places) in
      roots:=[states;transitions;max_tokens]@places
    | "ReachabilityDeadlock" when component_deadlock->
      roots:=[add(Request_ast.EF(0,Property.Deadlock))]
    | "UpperBounds" -> Option.iter(fun properties->
        Property.bounds properties |> List.iter(fun (_id,places)->
          ignore(add(Request_ast.Maximum(0,Request_ast.Tokens places))))) properties
    | "LTLCardinality" | "LTLFireability" ->
      Option.iter(fun properties->ignore(add(Request_ast.LTL(0,properties)))) properties
    | _ -> Option.iter(fun properties->
        Property.load properties |> List.iter(fun (property:Property.t)->
          let request=match property.formula with
            | Property.EF target->Request_ast.EF(0,target)
            | Property.AG condition->Request_ast.AG(0,condition)
            | formula->Request_ast.CTL(0,formula) in
          ignore(add request))) properties);
   let component_net=if marking_only then
       {net with transitions=Array.of_list(Array.to_list net.transitions |>
         List.filter(fun (tr:Petri.transition)->tr.delta<>[]))}
     else net in
   let decomposition=if component_deadlock || List.mem config.exam ["StateSpace";"UpperBounds";
      "ReachabilityCardinality";"ReachabilityFireability";"CTLCardinality";"CTLFireability"]
     then begin
       let original=Problem_graph.decompose ~check component_net in
       if config.reduction="structural" && not config.diagnostics
           && (config.auto_strat || config.strategy<>"explicit")
           && (config.exam<>"StateSpace" || (config.strategy<>"explicit" && config.multispace<>"force")) then
         let more_than=Option.fold ~none:1 ~some:(fun product->Array.length product.Problem_graph.children)
           original in
         if more_than>=Array.length net.places then original else begin
           progress "prepare" (Some "component_reduction");
           match Problem_graph.decompose_after_reduction ~more_than ~workers:config.workers
               ~constant_guards:(config.exam="StateSpace") ~check component_net with
           | Some _ as refined -> refined
           | None -> original
           | exception Out_of_memory -> Gc.full_major();original
         end
       else original
     end
     else None in
   Option.iter(fun (product:Problem_graph.decomposition)->
     let problem component=component.Problem_graph.id+1 in
     (match config.exam with
      | "StateSpace" ->
        let state_parts=Array.to_list(Array.map(fun component->Request_ast.State_count(problem component))product.children) in
        let state_product=add(Request_ast.Product state_parts) in
        roots:=state_product::!roots
      | "ReachabilityDeadlock"->
        let local=Array.to_list(Array.map(fun component->
          Request_ast.EF(problem component,Property.Deadlock))product.children) in
        roots:=add(Request_ast.All local)::!roots
      | "UpperBounds"->Option.iter(fun properties->
          Property.bounds properties |> List.iter(fun (id,places)->
            let parts=Array.to_list(Array.map(fun component->
              let local=List.filter(fun place->Array.exists(fun (p:Petri.place)->p.id=place)component.Problem_graph.net.places)places in
              if local=[] then None else Some(Request_ast.Maximum(problem component,Request_ast.Tokens local)))product.children)
              |>List.filter_map Fun.id in
            ignore id;
            roots:=add(Request_ast.Sum parts)::!roots))properties
      | "ReachabilityCardinality"|"ReachabilityFireability"|"CTLCardinality"|"CTLFireability" ->
        let rewrite=component_predicate product in
        Option.iter(fun properties->Property.load properties |> List.iter(fun (property:Property.t)->
          let local_query exists formula=match formula with
            | Property.True -> Some(Request_ast.Constant_bool_request true)
            | Property.False -> Some(Request_ast.Constant_bool_request false)
            | _ ->
              Option.map(fun component->
                if exists then Request_ast.EF(problem product.children.(component),formula)
                else Request_ast.AG(problem product.children.(component),formula))
                (request_predicate_component product formula) in
          let children op formulas exists=
            let requests=List.map(local_query exists)formulas in
            if List.for_all Option.is_some requests then
              Some(if op="all" then Request_ast.All(List.filter_map Fun.id requests)
                   else Request_ast.Any(List.filter_map Fun.id requests)) else None in
          let request=match property.formula with
            | Property.EF target -> (match rewrite target with
              | Property.And formulas->children "all" formulas true
              | Property.Or formulas->children "any" formulas true
              | formula->local_query true formula)
            | Property.AG target -> (match rewrite target with
              | Property.And formulas->children "all" formulas false
              | formula->local_query false formula)
            | _->None in
          Option.iter(fun request->let id=add request in roots:=id::!roots)request))properties
      | _->()) ) decomposition;
   let scheduled=Request_scheduler.order dag in
   let components=match decomposition with
     | None->1
     | Some product->Array.length product.children in
   let execution=match config.exam,decomposition with
     | "StateSpace",Some _->"attempt_exact_component_counts_then_global_fallback"
     | "UpperBounds",Some _->"attempt_component_maxima_then_global_fallback"
     | "ReachabilityDeadlock",Some _->"attempt_component_deadlock_then_global_fallback"
     | ("ReachabilityCardinality"|"ReachabilityFireability"|"CTLCardinality"|"CTLFireability"),Some _->"attempt_local_EF_AG_then_global_fallback"
     | _->"existing_global_solver" in
   let discarded=Option.fold ~none:[] ~some:(fun product->product.Problem_graph.disabled_transitions)
     decomposition in
   let summary=`Assoc[
     "enabled",`Bool true;
     "nodes",`Int(Request_ast.size dag);
     "scheduled_nodes",`Int(List.length scheduled);
     "shared_requests",`Int(max 0 (!submitted-Request_ast.size dag));
     "roots",`List(List.map(fun id->`Int id)(List.rev !roots));
     "components",`Int components;
     "decomposed",`Bool(Option.is_some decomposition);
     "certified_dead_transitions",`Int(List.length discarded);
     "global_stutter",`Bool(Option.fold ~none:false ~some:(fun product->product.Problem_graph.certificate.Problem_graph.has_global_stutter) decomposition);
     "execution",`String execution] in
   Some(summary,decomposition)
 end in
 match if generic_formula=None && initial_onesafe_eligible config then pt_initial_unsafe_place ~check net else None with
 | Some witness->initial_unsafe_result ~start ~parsed ~check ~progress config witness
 | None->
 let run_component filename properties config =
   Progress.without_answers(fun()->run_pt_with_fallback ~start ?properties filename config) in
 let local=match request_plan with
   | Some(_,Some product) when List.mem config.exam
       ["ReachabilityCardinality";"ReachabilityFireability";"CTLCardinality";"CTLFireability"]
       && not config.diagnostics ->
     Option.bind properties (solve_independent_reachability ~start ~check ~run_component ~marking_only config product)
   | _->None in
 let solve_remaining = Solver_adaptive.solve_remaining ~certified_bounds ~certified_predicates ~check ~component_deadlock ~config ~cooperative_ctl ~early_enabled ~early_ltl ~generic_formula ~grid_details ~grid_group ~local ~net ~paired_model ~parsed ~prefiltered_ids ~progress ~record_state_space_witness ~request_plan ~run_component ~start ~state_space_evidence ~state_space_metrics ~sum_cap
 in
 let solve_global properties remaining_ids =
   try solve_remaining properties with
   | (Error(Variable_limit,_) | Adaptive_error(Variable_limit,_,_)) as rejected->
     match variable_fallback with
     | None -> raise rejected
     | Some fallback -> fallback remaining_ids rejected in
 match local with
 | Some {input;remaining=(_::_ as remaining);verdicts;component_count;profiles}->
   let remaining_ids=List.map(fun (p:Property.t)->p.id)remaining in
   let result=with_request_properties remaining (fun path->solve_global (Some path) (Some remaining_ids)) in
   let open Yojson.Safe.Util in
   let fields=to_assoc result in
   let answers=Hashtbl.create (List.length input) in
   List.iter(fun (id,value)->Hashtbl.replace answers id value) (member "verdicts" result |> to_assoc);
   List.iter(fun (id,value)->Hashtbl.replace answers id value) verdicts;
   let verdicts_in_order=List.filter_map(fun (p:Property.t)->
     Option.map(fun value->p.id,value)(Hashtbl.find_opt answers p.id))input in
   let summary=match request_plan with Some(`Assoc summary,_)->summary | _->[] in
   let plan=`Assoc(["execution",`String "local_EF_AG_then_global";
      "local_properties",`Int(List.length verdicts);"global_properties",`Int(List.length remaining)]
      @ List.remove_assoc "execution" summary) in
   `Assoc(["verdicts",`Assoc verdicts_in_order;"request_plan",plan;
      "components",`Int component_count;"component_profiles",`List profiles]
      @ List.remove_assoc "verdicts" (List.remove_assoc "request_plan" fields))
 | _->solve_global properties prefiltered_ids
