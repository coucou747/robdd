open Status
open Solver_common
open Solver_serialization
open Solver_components
open Solver_temporal

exception Adaptive_error = Solver_common.Adaptive_error
let sha = Solver_common.sha
let inspect_auto_strat = Solver_inspection.inspect_auto_strat


let rec run_pt_with_fallback ?properties ?generic_formula ?parse_step
    ?variable_fallback ?net_override ?(seed_predicates=[]) ?(seed_bounds=[])
    ?seed_total
    ?(allow_deadlock_prefix=true)
    ?(start=Unix.gettimeofday()) ?(ltl_worker=false) ?(cooperative_ctl=false)
    ?ltl_executable ?(ltl_invariants=[]) ?(ltl_bounds=[]) path config =
 Config.validate config;
 let progress=Progress.create ~started:start () in
 progress "parse" parse_step;
 let check()=if Unix.gettimeofday()-.start > config.Config.timeout then fail Timeout "solver wall time exceeded" in
 let net=match net_override with Some net->net | None->Pnml.parse path in
 check();
 let parsed=Unix.gettimeofday() in
 let early_enabled=config.auto_strat && config.bounds="certified" && not config.diagnostics in
 let run_temporal_context ~check ~until ~cooperative_ctl ~invariants ~bounds selected queries =
   check();
   let now=Unix.gettimeofday() in
   let profile={config with Config.timeout=max 0.001 (until-.now);focus_property=None} in
   with_request_properties queries(fun properties->
     run_pt_with_fallback ~start:now ~ltl_worker:true ~cooperative_ctl
       ~ltl_invariants:invariants ~ltl_bounds:bounds ~net_override:selected
       ~properties path profile) in
 let deadlock_prefix=
   if early_enabled && allow_deadlock_prefix && generic_formula=None &&
      config.exam="ReachabilityDeadlock" && config.reduction="structural"
   then Deadlock_proof.forced_prefix ~check net else None in
 match deadlock_prefix with
 | Some prefix->
   let strings ids=`List(List.map(fun id->`String id)ids) in
   let trace ids =
     let transition=Property.transition_lookup net in
     let markings=List.fold_left(fun previous id->
       check();
       let event=transition id and marking=List.hd previous in
       if not(Petri.enabled event marking) then
         fail Internal_error "forced-prefix trace contains a disabled transition";
       Petri.fire event marking::previous)[Petri.initial net]ids in
     if Array.exists(fun event->check();Petri.enabled event (List.hd markings))net.transitions then
       fail Internal_error "forced-prefix trace does not end at a deadlock";
     deadlock_trace ids (List.rev markings) in
   (match prefix with
    | Deadlock_proof.Terminal_prefix ids->
      let proof=`Assoc["kind",`String "forced_deadlock_prefix";"prefix",strings ids] in
      deadlock_result ~implementation:"forced_deadlock_prefix" ~details:[] proof (trace ids) true
    | Deadlock_proof.Repeating_prefix(ids,entry)->
      let proof=`Assoc["kind",`String "forced_cycle";"prefix",strings ids;"loop",`Int entry] in
      deadlock_result ~implementation:"forced_deadlock_prefix" ~details:[] proof `Null false
    | Deadlock_proof.Prefix_suffix(ids,suffix)->
      let details=["prefix",strings ids;
        "removed_places",`Int(Array.length net.places-Array.length suffix.places);
        "removed_transitions",`Int(Array.length net.transitions-Array.length suffix.transitions)] in
      Progress.write "forced-deadlock-prefix.json" (`Assoc details);
      progress ~details "prepare" (Some "forced_deadlock_prefix");
      let result=run_pt_with_fallback ~start ~allow_deadlock_prefix:false
        ~net_override:suffix ?variable_fallback ?ltl_executable path config in
      let open Yojson.Safe.Util in
      let fields=to_assoc result in
      let fields=if member "deadlock" (member "verdicts" result)=`Bool true then
        let suffix_ids=member "trace" result |> member "transitions" |> to_list |> List.map to_string in
        ("trace",trace (ids@suffix_ids))::List.remove_assoc "trace" fields
        else fields in
      `Assoc(("forced_deadlock_prefix",`Assoc details)::fields))
 | None->
 let early_ltl=ref [] in
 let record_state_space_witness net witnesses key value path =
   let certificate=`Assoc["metric",`String key;"value",`String(Z.to_string value);
     "firings",`List(List.map(fun event->`String net.Petri.transitions.(event).id)path)] in
   witnesses:=certificate::!witnesses;
   if Progress.answer_snapshot()<>[] then
     Progress.write "state-space-witnesses.json" (`List(List.rev !witnesses)) in
 let solve = Solver_pt_pipeline.solve ~check ~config ~cooperative_ctl ~early_enabled ~early_ltl ~generic_formula ~net ~net_override ~parsed ~path ~progress ~record_state_space_witness ~start ~variable_fallback ~run_pt_with_fallback
 in
 let witness=match config.exam with
   | "ReachabilityFireability"->Some Property.fireability_witness
   | "ReachabilityCardinality"->Some Property.cardinality_witness
   | ("CTLCardinality"|"CTLFireability") when early_enabled->
     Some(fun f->Option.map(fun (goal,answer,_)->goal,answer)(Early_proofs.target f))
   | _->None in
 match properties,witness with
 | Some input_path,Some witness when not ltl_worker && generic_formula=None && config.bounds="certified"
     && not config.diagnostics && (config.auto_strat || config.strategy<>"explicit")->
   let input=Property.load input_path in
   let validate=Property.validator net in
   List.iter(fun (p:Property.t)->check();validate p.formula)input;
   progress "properties" (Some "initial_reachability_witnesses");
   let answers=Hashtbl.create (List.length input) in
   let publish id answer proof =
     Progress.verdict(id,`Bool answer);
     Hashtbl.add answers id (answer,proof) in
   let is_ctl=List.mem config.exam ["CTLCardinality";"CTLFireability"] in
   if is_ctl then begin
     progress "properties" (Some "ctl_logic");
     let simplify=Property.simplify_ctl ~canonical_fireability:early_enabled ~check Fun.id in
     List.iter(fun (p:Property.t)->match simplify p.formula with
       | Property.True->publish p.id true `Ctl_logic
       | Property.False->publish p.id false `Ctl_logic
       | _->())input
   end else
     initial_reachability_witnesses ~check
       ~timeout:(min 1. (max 0. (start+.config.timeout-.Unix.gettimeofday())*.0.02))
       ~on_result:(fun id answer firing->publish id answer (`Firing firing)) net witness input;
   let pending ()=List.filter(fun (p:Property.t)->not(Hashtbl.mem answers p.id))input in
   let facts=Reachability_feedback.create net in
   List.iter(fun predicate->Reachability_feedback.forbid facts (Property.Neg predicate))seed_predicates;
   List.iter(fun (id,bound)->Reachability_feedback.forbid facts
     (Property.Le(Property.Constant(Z.succ bound),Property.Tokens[id])))seed_bounds;
   let exclude_by_state_equation ~check ~deadline model requests =
     let encode=Property.state_equation_goals ~check model in
     let goals=List.filter_map(fun ((p:Property.t),formula)->
       Option.bind (witness formula)(fun (target,answer)->
         Option.bind (witness p.formula)(fun (original,original_answer)->
           if answer<>original_answer then None else
           Option.map(fun smt->(p.id,original,not answer),smt)(encode target))))requests in
     if goals<>[] then begin
       progress "properties" (Some "property_state_equation");
       let remaining=max 0. (deadline-.Unix.gettimeofday()) in
       State_equation.excluded ~sparse:true ~check ~timeout:(min 6. (remaining*.0.3))
         (Petri.reduction_net model) goals
       |> List.iter(fun (id,target,answer)->
         Reachability_feedback.forbid facts target;
         publish id answer `State_equation)
     end in
   let probe ~check:check_probe ~deadline =
     if early_enabled && config.reduction="structural" then begin
       Option.iter (Reachability_feedback.cap_total facts) (Early_proofs.total_bound ~check:check_probe net);
       exclude_by_state_equation ~check:check_probe ~deadline net
         (List.map(fun (p:Property.t)->p,p.formula)(pending ()))
     end;
     if pending ()<>[] && config.reduction="structural" then begin
       progress "properties" (Some "certified_reachability_bounds");
       let sample_reserve=if early_enabled then 0.4 else 0. in
       let now=Unix.gettimeofday() in
       let deadline=now+.(deadline-.now)*.(1.-.sample_reserve) in
       let check_probe ()=check_probe();if Unix.gettimeofday()>=deadline then raise Early_proofs.Budget in
       let budget=Planner_budget.{started=now;seconds=deadline-.now} in
       try
         let reduction=Reduction.analyze ~check:check_probe
           ~certified_bounds:(Reachability_feedback.certified_bounds facts) net config in
         let simplify=Property.simplify_reachable ~ctl:is_ctl ~certify_monotone:early_enabled ~check:check_probe
           ~additional_sums:(Reachability_feedback.sum_bounds facts) net reduction in
         if early_enabled then begin
           let encode=Property.state_equation_goals ~check:check_probe net in
           let goals=List.filter_map(fun (p:Property.t)->
             Option.bind (witness p.formula)(fun (target,answer)->
               Option.bind (Ltl_structure.affected_places ~check:check_probe net [target])(fun support->
                 if List.length support>256 then None else
                 Option.map(fun smt->(p.id,target,not answer),support,smt)(encode target))))(pending ()) in
           State_equation.exclude_with_invariants ~check:check_probe
             ~timeout:(min 3. (max 0. ((deadline-.Unix.gettimeofday())*.0.20)))
             ~bounds:(Reduction.bounds reduction) ~certified:(Reduction.certified reduction)
             ~sums:(Reachability_feedback.sum_bounds facts @ Reduction.reachable_sums reduction)
             ~weighted_sums:(List.map(fun (sum:Marking_facts.sum)->sum.terms,sum.limit,sum.exact)
               (Reduction.marking_sums reduction)) goals
           |> List.iter(fun (id,target,answer)->
             Reachability_feedback.forbid facts target;publish id answer `Certified_bounds)
         end;
         let transition=Property.transition_lookup net in
         let proved (p:Property.t) target witness_answer answer ~absent =
           if answer<>witness_answer && absent then Reachability_feedback.forbid facts target;
           publish p.id answer `Certified_bounds in
         let tasks=List.filter_map(fun (p:Property.t)->
           check_probe();
           let candidate=witness p.formula in
           match simplify p.formula with
           | (Property.True | Property.False) as value->
             let answer=value=Property.True in
             (match candidate with
              | Some(target,witness_answer)->
                let absent=answer<>witness_answer &&
                  (match Early_proofs.target p.formula with
                   | Some(_,_,true)->simplify target=Property.False
                   | _->true) in
                proved p target witness_answer answer ~absent
              | None->publish p.id answer `Certified_bounds);
             None
           | _->Option.bind candidate (fun (target,witness_answer)->
             Option.map(fun demands->p,target,witness_answer,demands)
               (Reachability_feedback.demands ~multi_place:early_enabled ~check:check_probe ~transition facts target)))(pending ()) in
         if tasks<>[] && config.encoding<>"nupn" then begin
           let initial=Petri.initial net in
           let initialize=Explicit.create_coverability_search ~check:check_probe ~budget net
             ~disabled:(Reduction.disabled_transitions reduction) ~initial
             ~certified:(Reduction.certified reduction) ~bounds:(Reduction.bounds reduction)
             (Reachability_feedback.sum_bounds facts @ Reduction.reachable_sums reduction) in
           let cover=initialize ~cache_terms:16_384 in
           let concrete=Property.concrete_predicate net in
           let rec visit left = function
             | []->()
             | (p,target,witness_answer,demands)::rest->
               check_probe();
               let now=Unix.gettimeofday() in
               let share=now+.(deadline-.now)/.float_of_int left in
               let rec try_demands complete = function
                 | []->if complete then proved p target witness_answer (not witness_answer) ~absent:true
                 | demand::rest->
                   match cover ~deadline:share demand with
                   | Explicit.Uncoverable->try_demands complete rest
                   | Explicit.Incomplete->
                     if Unix.gettimeofday()<share then try_demands false rest
                   | Explicit.Covered path->
                     let marking=Explicit.replay_coverability ~check:check_probe net initial demand path in
                     if not(concrete target marking) then
                       fail Internal_error "coverability witness does not satisfy its property";
                     let firings=List.map(fun event->net.transitions.(event).id)path in
                     let needs_step=match Early_proofs.target p.Property.formula with
                       | Some(_,_,step)->step | None->false in
                     if not needs_step || path<>[] then
                       publish p.Property.id witness_answer (`Coverability firings) in
               try_demands true demands;
               visit (left-1) rest in
           visit (List.length tasks) tasks
         end
       with Early_proofs.Budget | Planner_budget.Exhausted->()
     end;
     if early_enabled && (is_ctl || config.reduction="structural") then begin
       let observe,done_=Early_proofs.observer ~check:check_probe
          ~compile:(Property.concrete_predicate ~check:check_probe net) (pending ())
          ~publish:(fun id answer path->publish id answer (`Walk(List.rev path))) in
       if not(done_()) then begin
         progress "properties" (Some "concrete_property_witnesses");
         Early_proofs.walks ~check:check_probe net
           ~observe:(fun depth marking path->observe depth marking path;
             if done_() then raise Early_proofs.Finished)
           ~deadlock:(fun _->()) ~lasso:(fun _ _ _->())
       end
     end in
   let focused () = if early_enabled && config.exam="ReachabilityFireability" && config.reduction="structural"
      && Array.length net.transitions<=2048 && pending ()<>[] then
     Early_proofs.within ~check ~start config (fun check deadline->
       let queries=pending () in
       let count=List.length queries in
       let observe,done_=Early_proofs.observer ~check
         ~compile:(Property.concrete_predicate ~check net) queries
         ~publish:(fun id answer path->publish id answer (`Walk(List.rev path))) in
       let prefer=Early_proofs.fireability_preference ~check net in
       let exception Slice in
       List.iteri(fun i (p:Property.t)->
         check();
         if not(Hashtbl.mem answers p.id) then Option.iter(fun (goal,_)->
           progress "properties" (Some ("targeted_fireability_witness "^p.id));
           let now=Unix.gettimeofday() in
           let until=now+.(deadline-.now)/.float_of_int (count-i) in
           let check_slice ()=check();if Unix.gettimeofday()>=until then raise Slice in
           try Early_proofs.walks ~check:check_slice ~samples:128 ~seed:(38455+i)
             ~prefer:(prefer goal) net
             ~observe:(fun depth marking path->
               observe depth marking path;
               if done_() then raise Early_proofs.Finished;
               if Hashtbl.mem answers p.id then raise Slice)
             ~deadlock:(fun _->()) ~lasso:(fun _ _ _->())
           with Slice->())(Property.fireability_witness p.formula))queries) in
   let requests (_,rewrite,_) =
     List.map(fun (p:Property.t)->
       {p with formula=rewrite (Reachability_feedback.simplify facts p.formula)})(pending ()) in
   let symmetry ((net,rewrite,_) as problem) =
     let queries=requests problem in
     let predicates=Reachability_feedback.invariants facts rewrite in
     let source_places=Property.place_lookup net in
     let bounds=Reachability_feedback.certified_bounds facts
       |>List.filter(fun (id,_)->try ignore(source_places id);true with Error(Invalid_input,_)->false) in
     let baseline=net,queries,predicates,bounds in
     if not early_enabled || net_override<>None ||
        not(List.mem config.exam ["ReachabilityFireability";"CTLFireability"]) then baseline
     else
       let exception Limit in
       let until=Unix.gettimeofday()+.min 2. (config.timeout*.0.02) in
       let check_local ()=check();if Unix.gettimeofday()>=until then raise Limit in
       try
         with_request_properties queries (fun properties->
           match Auto_strategy.select ~check:check_local ~properties net config with
           | Auto_strategy.Symmetric_plan(_,_,_,_,_,Some quotient)->
             (match Population.map_properties ~check:check_local quotient queries with
              | Some mapped->quotient.net,mapped,
                Population.map_predicates ~check:check_local quotient predicates,
                Population.map_bounds ~check:check_local quotient bounds
              | None->baseline)
           | _->baseline)
       with Limit | Error((Unsupported | Variable_limit),_)->baseline
          | Out_of_memory->Gc.full_major();baseline in
   let split _ (net,queries,predicates,bounds) =
   if early_enabled && net_override=None && pending ()<>[] then begin
     Early_proofs.within ~check ~start config (fun check deadline->
       let analysis=Property_cone.create ~check net in
       let scopes=Hashtbl.create 8 in
       let ordered=ref [] in
       let original=Hashtbl.create (List.length input) in
       List.iter(fun (p:Property.t)->Hashtbl.add original p.id p.formula)input;
       List.iter(fun (p:Property.t)->
         check();
         let formula=Hashtbl.find original p.id in
         match witness p.formula,witness formula with
         | Some(target,answer),Some(original_target,original_answer) when answer=original_answer &&
             (match Early_proofs.target formula,Early_proofs.target p.formula with
              | Some(_,_,true),_ | _,Some(_,_,true)->false | _->true)->
           Option.iter(fun key->
             let peers=match Hashtbl.find_opt scopes key with
               | Some peers->peers
               | None->ordered:=key::!ordered;[] in
             Hashtbl.replace scopes key ((p,original_target,answer)::peers)
           )(Property_cone.support ~check analysis target)
         | _->())queries;
       let details=ref [] in
       let work=List.rev !ordered in
       List.iteri(fun index ((places,events) as key)->
         check();
         let timeout=min 5. (max 0. (deadline-.Unix.gettimeofday())/.float_of_int (List.length work-index)) in
         if timeout>0.05 then begin
           let scope=Property_cone.project analysis key in
           let validate=Property.validator scope and place=Property.place_lookup scope in
           let seed_predicates=List.filter(fun predicate->
             check();try validate predicate;true with Error(Invalid_input,_)->false)predicates in
           let seed_bounds=List.filter(fun (id,_)->
             check();try ignore(place id);true with Error(Invalid_input,_)->false)bounds in
           let requests=List.rev(Hashtbl.find scopes key) in
           let child={config with timeout;requests_ast=false} in
           progress ~details:["places",`Int(List.length places);"transitions",`Int(List.length events)]
             "properties" (Some "closed_property_cone");
           let local=Hashtbl.create (List.length requests) in
           let request_index=Hashtbl.create (List.length requests) in
           List.iter(fun ((p:Property.t),target,answer)->Hashtbl.add request_index p.id (target,answer))requests;
           let remember (id,value)=match Hashtbl.find_opt request_index id,value with
             | Some _,`Bool _->Hashtbl.replace local id value
             | _->() in
           let result=try
             with_request_properties (List.map(fun (p,_,_)->p)requests)(fun properties->
               Progress.with_verdict_observer remember (fun()->
                 Some(run_pt_with_fallback ~properties ~net_override:scope
                   ~seed_predicates ~seed_bounds path child)))
           with Error((Timeout|Unsupported|Out_of_memory|Variable_limit|Bound_exceeded),_)
              | Adaptive_error((Timeout|Unsupported|Out_of_memory|Variable_limit|Bound_exceeded),_,_)->None
              | Out_of_memory->Gc.full_major();None in
           let open Yojson.Safe.Util in
           Option.iter(fun result->List.iter remember (member "verdicts" result |> to_assoc))result;
           let verdicts=List.filter_map(fun ((p:Property.t),target,witness_answer)->
             match Hashtbl.find_opt local p.id with
             | Some(`Bool answer as value)->
               if answer<>witness_answer then Reachability_feedback.forbid facts target;
               publish p.id answer `Cone;
               Some(p.id,value)
             | _->None)requests in
           details:=`Assoc["places",`Int(List.length places);"transitions",`Int(List.length events);
             "verdicts",`Assoc verdicts]::!details;
           Progress.write "property-cones.json" (`List(List.rev !details))
         end)work)
   end in
   let last_reduction=ref (-1) in
   let reduce _ =
     let revision=Hashtbl.length answers in
     if revision= !last_reduction || config.encoding="nupn" then None else begin
       last_reduction:=revision;
       match Reachability_feedback.reduce ~check facts with
       | None->None
       | Some(reduced,rewrite,details)->
         progress ~details "prepare" (Some "reachability_feedback");
         Some(reduced,rewrite,["reachability_feedback",`Assoc details])
     end in
   let prove ~pass (model,rewrite,_) =
     if pass=1 then begin
       if early_enabled && is_ctl && pending ()<>[] then begin
         let now=Unix.gettimeofday() in
         let deadline=now+.min 8. (max 0. (start+.config.timeout-.now)*.0.04) in
         let evidence=ref [] in
         progress "properties" (Some "concrete_ctl_lassos");
         Early_proofs.ctl_lassos ~check ~deadline net (pending ()) (fun id answer proofs->
           if not(Hashtbl.mem answers id) then begin
             let lassos=List.map(fun (firings,loop)->`Assoc["loop",`Int loop;
               "firings",`List(List.map(fun id->`String id)firings)])proofs in
             evidence:=`Assoc["id",`String id;"verdict",`Bool answer;"lassos",`List lassos]::!evidence;
             Progress.write "ctl-lassos.json" (`List(List.rev !evidence));
             publish id answer `Certified_bounds
           end);
         if pending ()<>[] then
           let until=Unix.gettimeofday()+.min 6. (max 0. (start+.config.timeout-.Unix.gettimeofday())*.0.04) in
           (try Pt_observation_symmetry.prove_ctl ~check ~deadline:until net (pending ()) (fun id answer states->
             progress ~details:["orbits",`Int states] "properties" (Some "pt_ctl_symmetry");
             Option.iter (fun (p:Property.t)->match Early_proofs.target p.formula with
               | Some(goal,target_answer,false) when answer<>target_answer->Reachability_feedback.forbid facts goal
               | _->())(List.find_opt(fun (p:Property.t)->p.id=id)input);
             publish id answer `Certified_bounds)
            with Early_proofs.Budget->())
       end;
       Early_proofs.within ~check ~start config (fun check deadline->probe ~check ~deadline);
       focused ();
       if early_enabled && is_ctl && pending ()<>[] then begin
         let now=Unix.gettimeofday() in
         let remaining=max 0. (start+.config.timeout-.now) in
         let deadline=now+.min 5. (remaining*.0.04) in
         let check_prefix ()=check();if Unix.gettimeofday()>=deadline then raise Early_proofs.Budget in
         try
           progress "properties" (Some "concrete_ctl_prefix");
           let decide=Early_proofs.ctl_prefix ~check:check_prefix ~deadline:(now+.(deadline-.now)*.0.4) net in
           List.iter(fun (p:Property.t)->Option.iter(fun answer->
             (match Early_proofs.target p.formula with
              | Some(goal,target_answer,false) when answer<>target_answer->Reachability_feedback.forbid facts goal
              | _->());
             publish p.id answer `Certified_bounds)(decide p.formula))(pending ())
         with Early_proofs.Budget->()
       end
     end else begin
       let simplify (p:Property.t)=rewrite (Reachability_feedback.simplify facts p.formula) in
       List.iter(fun (p:Property.t)->
         match simplify p with
         | Property.True->publish p.id true `Certified_bounds
         | Property.False->publish p.id false `Certified_bounds
         | _->())(pending ());
       if model!=net && pending ()<>[] then
         Early_proofs.within ~check ~start config (fun check deadline->
           exclude_by_state_equation ~check ~deadline model
             (List.map(fun p->p,simplify p)(pending ())))
     end in
   let deadline=Unix.gettimeofday()+.min 90. (config.timeout*.0.15) in
   let reduced_net,rewrite,reduction_details=Property_optimization.run
     ~check ~available:(fun()->Unix.gettimeofday()<deadline) ~pending ~prove ~reduce
     ~symmetry ~split (net,Fun.id,[]) in
   let sum_cap=Reachability_feedback.total_bound facts in
   let certified_predicates=Reachability_feedback.invariants facts rewrite in
   let remaining=List.map(fun (p:Property.t)->
     {p with formula=rewrite (Reachability_feedback.simplify facts p.formula)})(pending ()) in
   let ctl_plan=if not ltl_worker && early_enabled && is_ctl && remaining<>[] then
       let exception Limit in
       let until=Unix.gettimeofday()+.min 3. (config.timeout*.0.02) in
       let check_local ()=check();if Unix.gettimeofday()>=until then raise Limit in
       (try Population.ctl_plan ~check:check_local ~cardinality:(config.exam="CTLCardinality")
         reduced_net remaining with Limit->[])
     else [] in
   let rec temporal_depth = function
     | Property.EX f | AX f | EF f | AF f | EG f | AG f->1+temporal_depth f
     | EU(a,b) | AU(a,b)->1+max (temporal_depth a) (temporal_depth b)
     | Neg f->temporal_depth f
     | And fs | Or fs->List.fold_left(fun depth f->max depth (temporal_depth f))0 fs
     | True | False | Deadlock | Fireable _ | Le _->0 in
   let nested=List.exists(fun (p:Property.t)->temporal_depth p.formula>=3)remaining in
   let cooperative=
     not ltl_worker && (ctl_plan<>[] || (is_ctl && early_enabled && List.length remaining>1 &&
        Option.is_none(Petri.connected_unit_transfers ~check reduced_net) &&
        (nested || not(Property_cone.share_context ~check reduced_net remaining))))
     in
   if not cooperative && Hashtbl.length answers=0 && reduced_net==net then
     solve ?sum_cap ~certified_predicates net (Reachability_feedback.certified_bounds facts) properties None else
   let witnesses=List.filter_map(fun (p:Property.t)->
     match Hashtbl.find_opt answers p.id with
     | Some(answer,`Firing firing)->
       Some(`Assoc["id",`String p.id;"verdict",`Bool answer;
         "transitions",`List(Option.to_list(Option.map(fun id->`String id)firing))])
     | _->None)input in
   let certified=List.filter_map(fun (p:Property.t)->
     match Hashtbl.find_opt answers p.id with
     | Some(answer,(`Certified_bounds | `State_equation | `Cone | `Ctl_logic))->Some(p.id,`Bool answer)
     | _->None)input in
   let coverability=List.filter_map(fun (p:Property.t)->
     match Hashtbl.find_opt answers p.id with
     | Some(answer,(`Coverability firings | `Walk firings))->
       Some(`Assoc["id",`String p.id;"verdict",`Bool answer;
         "transitions",`List(List.map(fun id->`String id)firings)])
     | _->None)input in
   let fields,computed=match remaining with
     | []->
       let implementation=if coverability<>[] then "reachability_coverability_witnesses"
         else if certified=[] then "initial_reachability_witnesses"
         else "certified_reachability_bounds" in
       ["implementation",`String implementation;
        "states",`Null;"deadlocks",`Null;"nodes",`Null;"trace",`Null;
        "variables",`Int 0;"reachability_complete",`Bool false;
        "counting",`Null;"native_stats",`Null;"native_peak_bytes",`Null;
        "timings",`Assoc["parse",`Float(parsed-.start);
          "prepare",`Float 0.;"solve",`Float 0.;
          "properties",`Float(Unix.gettimeofday()-.parsed);"count_exact",`Float 0.]], []
     | _->
       let ids=List.map(fun (p:Property.t)->p.id)remaining in
       let bounds=Reachability_feedback.certified_bounds facts in
       let result=match cooperative with
         | true->
           cooperative_temporal ~run_context:run_temporal_context ~check ~start ~guard_seeds:[]
             ~progress:(fun ~details phase step->progress ~details phase step)
             ~certified_predicates ~certified_bounds:bounds ?variable_fallback ~ctl_plan config reduced_net remaining []
         | false->
           with_request_properties remaining(fun path->
             solve ?sum_cap ~certified_predicates reduced_net bounds (Some path) (Some ids)) in
       let open Yojson.Safe.Util in
       List.remove_assoc "verdicts" (to_assoc result), member "verdicts" result |> to_assoc in
   let verdicts=List.filter_map(fun (p:Property.t)->
     match Hashtbl.find_opt answers p.id with
     | Some(answer,_)->Some(p.id,`Bool answer)
     | None->Option.map(fun value->p.id,value)(List.assoc_opt p.id computed))input in
   let fields=match List.assoc_opt "proof" fields with
     | Some(`Assoc proof) when List.assoc_opt "kind" proof=Some(`String "verified_fireability_witnesses")->
       let open Yojson.Safe.Util in
       let later=List.assoc "witnesses" proof |> to_list in
       let all=List.map(fun evidence->member "id" evidence |> to_string,evidence)(witnesses @ later) in
       let ordered=List.filter_map(fun (p:Property.t)->List.assoc_opt p.id all)input in
       let proof=`Assoc(("witnesses",`List ordered)::List.remove_assoc "witnesses" proof) in
       ("proof",proof)::List.remove_assoc "proof" fields
     | _->fields in
   let certified=if certified=[] then [] else ["certified_verdicts",`Assoc certified] in
   let coverability=if coverability=[] then [] else ["coverability_witnesses",`List coverability] in
   let state_equation=List.filter_map(fun (p:Property.t)->
     match Hashtbl.find_opt answers p.id with
     | Some(answer,`State_equation)->Some(p.id,`Bool answer)
     | _->None)input in
   let equation_details=if state_equation=[] then [] else ["state_equation_verdicts",`Assoc state_equation] in
   let ctl_logic=List.filter_map(fun (p:Property.t)->
     match Hashtbl.find_opt answers p.id with
     | Some(answer,`Ctl_logic)->Some(p.id,`Bool answer)
     | _->None)input in
   let logic_details=if ctl_logic=[] then [] else ["ctl_logic_verdicts",`Assoc ctl_logic] in
   `Assoc(["verdicts",`Assoc verdicts;"initial_witnesses",`List witnesses]
     @ certified @ coverability @ equation_details @ logic_details @ reduction_details @ fields)
 | _ when early_enabled && not ltl_worker && List.mem config.exam ["LTLCardinality";"LTLFireability"] ->
   let path=match properties with Some path->path | None->fail Invalid_input "--properties is required" in
   let input=Property.load_ltl path in
   let expected=List.length input and evidence=ref [] in
   let witness_events=Hashtbl.create 16 in
   let remember path=List.iter(fun id->Hashtbl.replace witness_events id ())path in
   let publish id answer details =
     let verdict=id,`Bool answer in
     Progress.verdict verdict;
     early_ltl:=verdict::!early_ltl;
     evidence:=`Assoc(("id",`String id)::details)::!evidence in
   progress "properties" (Some "concrete_ltl_lassos");
   (try Early_proofs.within ~check ~start config (fun check deadline->
     let structure=Ltl_structure.analyze ~check net in
     let now=Unix.gettimeofday() in
     let witness_deadline=now+.(deadline-.now)*.0.8 in
     let check_witness ()=check();if Unix.gettimeofday()>=witness_deadline then raise Early_proofs.Budget in
     (try Early_proofs.ltl ~check:check_witness ~deadline:witness_deadline ~structure net config path
        ~on_input:ignore
        ~publish_prefix:(fun id path->remember path;publish id false ["kind",`String "concrete_prefix";
          "transitions",`List(List.map(fun id->`String id)path)])
        ~publish_absorbing:(fun id path->remember path;publish id false ["kind",`String "absorbing_observations";
          "transitions",`List(List.map(fun id->`String id)path)])
        (fun id answer witness->
          let details=match witness with
            | None->["kind",`String "certified_ltl_predicate"]
            | Some(path,loop)->remember path;["kind",`String "concrete_lasso";
                "transitions",`List(List.map(fun id->`String id)path);"loop",`Int loop] in
          publish id answer details)
      with Early_proofs.Budget | Early_proofs.Finished | Planner_budget.Exhausted->());
     if expected<>List.length !early_ltl then
       Ltl.prove_projections ~check ~deadline ~structure ~progress:(fun phase step->progress phase step)
         ~skip:(List.map fst !early_ltl) net config path
         (fun id states->publish id true ["kind",`String "ltl_projection";"states",`Int states]))
    with Error(Unsupported,_)->());
   if expected<>List.length !early_ltl then
     Early_proofs.within ~check ~start config (fun check deadline->
       try Ltl.prove_symmetry ~check ~deadline ~progress:(fun phase step->progress phase step)
         ~skip:(List.map fst !early_ltl) net config path
         (fun id answer states->publish id answer ["kind",`String "ltl_symmetry_quotient";"states",`Int states])
       with Error(Unsupported,_)->());
   if !evidence<>[] then Progress.write "early-ltl-witnesses.json" (`List(List.rev !evidence));
   if expected=List.length !early_ltl then
     `Assoc["implementation",`String "early_ltl_proofs";
       "states",`Null;"deadlocks",`Null;"nodes",`Null;"trace",`Null;"variables",`Int 0;
       "reachability_complete",`Bool false;"verdicts",`Assoc(List.rev !early_ltl)]
   else
     let guard_seeds=Array.fold_left(fun acc (tr:Petri.transition)->
       if Hashtbl.mem witness_events tr.id then
         List.fold_left(fun acc (p,_)->p::acc)acc tr.delta else acc)[] net.transitions
       |>List.sort_uniq Int.compare in
     cooperative_temporal ~run_context:run_temporal_context ~check ~start ~guard_seeds
       ~progress:(fun ~details phase step->progress ~details phase step) config net input !early_ltl

 | _ when ltl_worker->solve ~certified_predicates:ltl_invariants net ltl_bounds properties None
 | _ when early_enabled && List.mem config.exam ["Liveness";"QuasiLiveness"] ->
   let result=ref None in
   progress "properties" (Some "concrete_liveness_witnesses");
   Early_proofs.within ~check ~start config (fun check deadline->
     Early_proofs.global_exam ~check ~deadline net config generic_formula
       (fun answer kind evidence->
         let verdict=config.exam,`Bool answer in
         Progress.verdict verdict;
         result:=Some(`Assoc["implementation",`String kind;
           "states",`Null;"deadlocks",`Null;"nodes",`Null;"trace",`Null;"variables",`Int 0;
           "reachability_complete",`Bool false;"verdicts",`Assoc[verdict];
           "proof",`Assoc(("kind",`String kind)::evidence)])));
   (match !result with Some result->result | None->solve net [] properties None)
 | _ when early_enabled && config.exam="StateSpace"->
   let metrics=Hashtbl.create 2 and bounds=Hashtbl.create (Array.length net.places) in
   let certified_total=ref seed_total in
   let witnesses=ref [] in
   let tighten place cap=
     let cap=Option.fold ~none:cap ~some:(Z.min cap)(Hashtbl.find_opt bounds place) in
     Hashtbl.replace bounds place cap in
   let cap_total total=
     certified_total:=Some(Option.fold ~none:total ~some:(Z.min total)!certified_total);
     Array.iter(fun(p:Petri.place)->tighten p.id total)net.places in
   List.iter(fun(p,cap)->tighten p cap)seed_bounds;
   Option.iter cap_total seed_total;
   progress "properties" (Some "certified_state_space_maxima");
   Early_proofs.within ~check ~start config (fun check deadline->
     Early_proofs.state_space ~check ~deadline net config
       ~on_total:cap_total
       ~on_bounds:(List.iter(fun(p,cap)->tighten p cap))
       ~on_witness:(record_state_space_witness net witnesses)
       (fun key value->
         if key="max_token_in_place" then
           Array.iter(fun(p:Petri.place)->tighten p.id value)net.places;
         if key="max_token_per_marking" then cap_total value;
         Progress.exact_metric key (`String(Z.to_string value));Hashtbl.replace metrics key value));
   let phase=ref None in
   if net_override=None && config.requests_ast && config.reduction="structural" then
     Early_proofs.within ~check ~start config (fun check _->
       phase:=Early_proofs.initial_phase ~check net);
   let from_after=match !phase with
     | None->None
     | Some phase->
       let initial=Petri.initial net in
       let max_place=Array.fold_left Z.max Z.zero initial
       and total=Array.fold_left Z.add Z.zero initial in
       let transform key = function
         | `String n as value->
           let exactly f=`String(Z.to_string(f(Z.of_string n))) in
           (match key with
            | "states" | "transitions"->exactly Z.succ
            | "max_token_in_place"->exactly (Z.max max_place)
            | "max_token_per_marking"->exactly (Z.max total)
            | _->value)
         | value->value in
       let proof=["entry_transition",`String phase.entry;"separator",`String phase.separator] in
       progress ~details:proof "prepare" (Some "state_space_initial_phase");
       Progress.write "state-space-phase.json" (`Assoc proof);
       try
         let result=Progress.with_metric_transform transform (fun()->
           run_pt_with_fallback ~start ~net_override:phase.after
             ~seed_bounds:(Hashtbl.to_seq bounds |>List.of_seq) ?seed_total:!certified_total path config) in
         (match result with
          | `Assoc fields->
            let fields=List.map(fun (key,value)->key,transform key value)fields in
            Some(`Assoc(("initial_phase",`Assoc proof)::fields))
          | _->None)
       with Error((Unsupported | Variable_limit),_) | Adaptive_error((Unsupported | Variable_limit),_,_)->None in
   let result=match from_after with Some result->result | None->
     solve ?sum_cap:!certified_total ~state_space_metrics:(Hashtbl.to_seq metrics |> List.of_seq)
       ~state_space_evidence:!witnesses net (Hashtbl.to_seq bounds |> List.of_seq) properties None in
   (match result with
    | `Assoc fields->
      `Assoc(Hashtbl.fold(fun key value fields->
        let value=`String(Z.to_string value) in
        match List.assoc_opt key fields with
        | None | Some `Null->(key,value)::List.remove_assoc key fields
        | Some exact when exact=value->fields
        | Some _->fail Internal_error ("conflicting exact measures for "^key))metrics fields)
    | result->result)
 | _->solve net [] properties None

let run_ltl_job job =
 let open Yojson.Safe.Util in
 let job=Yojson.Safe.from_file job in
 let id=member "id" job |> to_string and generation=member "generation" job |> to_int in
 let option_value = function
   | `String v->v | `Int v->string_of_int v | `Bool v->string_of_bool v
   | `Float v->Printf.sprintf "%.17g" v
   | _->fail Invalid_input "invalid isolated LTL option" in
 let config=List.fold_left(fun config (key,value)->Config.apply config key (option_value value))
   Config.defaults (member "config" job |> to_assoc) in
 if not(List.mem config.exam ["LTLCardinality";"LTLFireability";"CTLCardinality";"CTLFireability"]) then
   fail Invalid_input "isolated worker requires a temporal examination";
 let model=member "model" job |> to_string and properties=member "properties" job |> to_string in
 let ltl_invariants=Property.load_ltl (member "invariants" job |> to_string)
   |> List.map(fun (p:Property.t)->p.formula) in
 let ltl_bounds=member "bounds" job |> to_assoc
   |> List.map(fun (id,n)->id,Z.of_string(to_string n)) in
 Progress.start_answers [];
 let cooperative_ctl=member "cooperative_ctl" job=`Bool true in
 let result=run_pt_with_fallback ~ltl_worker:true ~cooperative_ctl ~ltl_invariants ~ltl_bounds ~properties model config in
 Progress.complete_answers result;
 `Assoc["id",`String id;"generation",`Int generation;"status",`String "SOLVED";"result",result]

let optional_metrics = function
 | `Assoc fields->
   let missing=List.filter_map(fun key->
     if List.mem_assoc key fields then None else Some(key,`Null))
     ["states";"transitions";"max_token_per_marking";"max_token_in_place";
      "deadlocks";"nodes";"nodes_source";"counting"] in
   `Assoc(fields @ missing)
 | value->value

let run_pt ?properties ?generic_formula ?parse_step ?start path config =
 run_pt_with_fallback ?properties ?generic_formula ?parse_step ?start path config |> optional_metrics

let run ?native_unfolder ?properties path config =
  Solver_colored.run ~run_pt ~run_pt_with_fallback ?native_unfolder ?properties path config |> optional_metrics
