open Status
open Solver_common
open Solver_serialization

let ltl_worker_status ~id ~generation result =
 let open Yojson.Safe.Util in
 let message=match member "message" result with `String message->message | _->"invalid isolated LTL result" in
 match member "status" result with
 | `String "SOLVED" when member "generation" result=`Int generation && member "id" result=`String id->
   let solved=member "result" result in
   (match member "verdicts" solved with
    | `Assoc [key,`Bool answer] when key=id->
      let trace=if answer then `Null else
        match member "ltl" solved with
        | `Assoc _ as ltl->
          (match member "counterexamples" ltl with `Assoc traces->
            List.assoc_opt id traces |> Option.value ~default:`Null | _->`Null)
        | _->`Null in
      Result.Ok(answer,trace)
    | _->Result.Error(Ltl_isolation.Error message))
 | `String "TIMEOUT"->Result.Error Ltl_isolation.Time
 | `String "OUT_OF_MEMORY"->Result.Error Ltl_isolation.Memory
 | `String "UNSUPPORTED" when member "variable_limit" result=`Bool true->
   Result.Error(Ltl_isolation.Variable_limit message)
 | `String "UNSUPPORTED"->Result.Error(Ltl_isolation.Unsupported message)
 | _->Result.Error(Ltl_isolation.Error message)

let run_temporal_worker ~executable ~check ~until ~memory ~directory ?on_progress
    ?(cooperative_ctl=false)
    ~id ~generation ~invariants ~bounds ~config net properties =
 let file name=Filename.concat directory name in
 let model=file "model.pnml" and job=file "job.json" in
 write_component_pnml model net;
 let invariants=List.mapi(fun i formula->Property.{id="invariant-"^string_of_int i;formula})invariants in
 let bounds=List.map(fun (id,n)->id,`String(Z.to_string n))bounds in
 let queries=file "query.xml" and predicates=file "invariants.xml" in
 write_request_properties queries properties;
 write_request_properties predicates invariants;
 let config={config with Config.timeout=max 0.001 (until-.Unix.gettimeofday()-.0.2);
   memory=string_of_int(memory/10*7);focus_property=None} in
 Yojson.Safe.to_file job (`Assoc["id",`String id;"generation",`Int generation;
   "model",`String model;"properties",`String queries;"invariants",`String predicates;
   "bounds",`Assoc bounds;"config",Config.to_json config;"cooperative_ctl",`Bool cooperative_ctl]);
 Ltl_isolation.supervise ~check ~deadline:until ~memory ~directory ?on_progress
   [executable;"--ltl-worker";job]

let cooperative_temporal ~run_context ~check ~start ~progress ~guard_seeds
    ?(certified_predicates=[]) ?(certified_bounds=[]) ?variable_fallback ?(ctl_plan=[])
    (config:Config.t) (net:Petri.t) input initial_answers =
 let ctl=List.mem config.exam ["CTLCardinality";"CTLFireability"] in
 let logic=if ctl then "ctl" else "ltl" in
 let facts=Reachability_feedback.create net in
 List.iter(fun predicate->Reachability_feedback.forbid facts (Property.Neg predicate))certified_predicates;
 let place=Property.place_lookup net in
 List.iter(fun (id,cap)->
   try ignore(place id);
     Reachability_feedback.forbid facts (Property.Le(Property.Constant(Z.succ cap),Property.Tokens[id]))
   with Error(Invalid_input,_)->())certified_bounds;
 let known=Hashtbl.create 8 and answers=Hashtbl.create (List.length input) in
 let original=Hashtbl.create (List.length input) in
 List.iter(fun (p:Property.t)->Hashtbl.add original p.id p)input;
 let generation=ref 0 in
 let record ?(publish=true) id answer =
   let p=Hashtbl.find original id in
   if not(Hashtbl.mem answers id) then begin
     Hashtbl.add answers id answer;
     if publish then Progress.verdict(id,`Bool answer);
     let remember condition =
       if Hashtbl.mem known condition then false else begin
         Hashtbl.add known condition ();incr generation;true
       end in
     if ctl then begin
       match Early_proofs.target p.formula with
       | Some(goal,witness_answer,false) when answer<>witness_answer->
         if remember (Property.Neg goal) then Reachability_feedback.forbid facts goal
       | _->()
     end else Reachability_feedback.learn_ltl facts p.formula answer ~remember
   end in
 List.iter(fun (id,value)->match value with `Bool answer->record id answer | _->assert false)initial_answers;
 let pending ()=List.filter_map(fun (p:Property.t)->
   if Hashtbl.mem answers p.id then None else Some p.id)input in
 let static_formulas=Hashtbl.create 16 in
 if config.reduction="structural" && pending ()<>[] then begin
   let exception Expired in
   let deadline=Unix.gettimeofday()+.min 5. (max 0. (start+.config.timeout-.Unix.gettimeofday())*.0.02) in
   let check_probe ()=check();if Unix.gettimeofday()>=deadline then raise Expired in
   (try
      let reduction=Reduction.analyze ~check:check_probe ~guard_seeds net config in
      let simplify=Property.simplify_reachable ~ctl ~certify_monotone:true ~check:check_probe net reduction in
      let dead=ref 0 in
      Array.iteri(fun i (event:Petri.transition)->
        check_probe();
        if (Reduction.disabled_transitions reduction).(i) then begin
          incr dead;
          Reachability_feedback.forbid facts (Property.Fireable[event.id])
        end)net.transitions;
      Array.iteri(fun i value->
        check_probe();
        Option.iter(fun tokens->
          let id=net.places.(i).id in
          let place=Property.Tokens[id] in
          Reachability_feedback.forbid facts (Property.Le(Property.Constant(Z.succ tokens),place));
          if Z.sign tokens>0 then
            Reachability_feedback.forbid facts (Property.Le(place,Property.Constant(Z.pred tokens))))value
      )(Reduction.constants reduction);
      List.iter(fun id->
        let p=Hashtbl.find original id in
        let formula=simplify p.formula in
        if formula<>p.formula then Hashtbl.add static_formulas id formula)(pending ());
      Progress.write (logic^"-structural-facts.json") (`Assoc[
        "rewritten_formulas",`Int(Hashtbl.length static_formulas);
        "disabled_transitions",`Int !dead;
        "positive_marking_sums",`Int(List.length (Reduction.marking_sums reduction))])
    with Expired->())
 end;
 let reduced=ref net and rewritten=Hashtbl.create 16 and rewrite_fact=ref Fun.id in
 let prepared=ref (-1) in
 let rec refresh () =
   if !prepared<> !generation then begin
     check();prepared:= !generation;
     let model,rewrite=match Reachability_feedback.reduce ~check facts with
       | None->net,Property.simplify_ctl ~check Fun.id
       | Some(model,rewrite,_)->model,rewrite in
     reduced:=model;rewrite_fact:=rewrite;
     List.iter(fun id->
       let p=Hashtbl.find original id in
       let source=Option.value ~default:p.formula (Hashtbl.find_opt static_formulas id) in
       let formula=rewrite (Reachability_feedback.simplify facts source) in
       match formula with
       | Property.True->record id true
       | Property.False->record id false
       | formula->Hashtbl.replace rewritten id {p with formula})(pending ());
     refresh ()
   end in
 let started=Unix.gettimeofday() in
 let filename=if ctl then "ctl-isolated-profile.json" else "ltl-profile.json" in
 let profile=Progress.create ~filename ~started:start () in
 let history=ref [] in
 let save current =
   history:=current::List.take (min 127 (List.length !history)) !history;
   profile ~details:["current",current;"attempts",`List(List.rev !history)]
     "properties" (Some(logic^"_cooperative_schedule")) in
 let fallback_attempted=ref false in
 let quotients=ref None in
 let ctl_quotient version property =
   if not ctl then None else
   let plans=match !quotients with
     | Some (key,plans) when key=version->plans
     | _->
       let exception Expired in
       let deadline=Unix.gettimeofday()+.min 3. (config.timeout*.0.02) in
       let check_probe ()=check();if Unix.gettimeofday()>=deadline then raise Expired in
       let queries=List.map(Hashtbl.find rewritten)(pending ()) in
       let groups=
         if version=0 && !reduced==net && ctl_plan<>[] then
           List.map(fun (quotient,planned)->
             let mapped=List.filter_map(fun (p:Property.t)->
               if Hashtbl.mem answers p.id then None else
               match Population.map_properties ~check quotient [Hashtbl.find rewritten p.id] with
               | Some [p]->Some p | _->None)planned in
             quotient,mapped)ctl_plan
         else try Population.ctl_plan ~check:check_probe ~cardinality:(config.exam="CTLCardinality")
           !reduced queries with Expired->[] in
       let plans=Hashtbl.create (List.length queries) in
       List.iter(fun (q,mapped)->List.iter(fun (p:Property.t)->
         if not(Hashtbl.mem plans p.id) then Hashtbl.add plans p.id (q,p))mapped)groups;
       quotients:=Some(version,plans);
       plans in
   Hashtbl.find_opt plans property.Property.id in
 let reuse_trace trace =
   let open Yojson.Safe.Util in
   if not ctl && trace<>`Null then begin
     let until=Unix.gettimeofday()+.0.5 in
     let check_replay ()=check();if Unix.gettimeofday()>=until then raise Early_proofs.Budget in
     try
       let loop=member "loop_start" trace |> to_int in
       let firings=member "steps" trace |> to_list |> List.map(fun step->
         match member "transition" step with
         | `Null->None | name->Some(to_string name)) in
       Option.iter(fun markings->
         List.iter(fun id->
           if not(Early_proofs.ltl_holds ~check:check_replay net markings loop (Hashtbl.find original id).formula)
           then record id false)(pending ()))
         (Early_proofs.replay_ltl_cycle ~check:check_replay net ~loop firings)
     with Early_proofs.Budget | Type_error _->()
   end in
 let context_certificates quotient =
   let invariants=Reachability_feedback.invariants facts !rewrite_fact in
   let bounds=Reachability_feedback.certified_bounds facts
     |> List.filter(fun (id,_)->Array.exists(fun (p:Petri.place)->p.id=id)(!reduced).places) in
   match quotient with
   | None->invariants,bounds
   | Some q->Population.map_predicates ~check q invariants,Population.map_bounds ~check q bounds in
 let exception New_facts in
 let execute_local run ~until ~cooperative_ctl ~invariants ~bounds selected queries =
   let version= !generation in
   let ids=List.map(fun(p:Property.t)->p.id)queries in
   let observe (id,value)=match value with
     | `Bool answer when List.mem id ids->record ~publish:false id answer
     | _->() in
   let after_pass ()=
     if !generation<>version && pending()<>[] then raise New_facts in
   try
     let value=Progress.with_additional_verdict_observer observe (fun()->
       Property_schedule.with_pass_observer after_pass (fun()->
         run ~check ~until ~cooperative_ctl ~invariants ~bounds selected queries)) in
     (match value with
      | `Assoc fields->
        (match List.assoc_opt "ltl" fields with
         | Some(`Assoc ltl)->
           (match List.assoc_opt "counterexamples" ltl with
            | Some(`Assoc traces)->List.iter(fun(_,trace)->reuse_trace trace)traces
            | _->())
         | _->())
      | _->());
     Result.Ok value
   with
   | New_facts->Result.Error `Refresh
   | Robdds.C68MT.Deadline_exceeded | Error(Timeout,_) | Adaptive_error(Timeout,_,_)->Result.Error(`Failure Ltl_isolation.Time)
   | Out_of_memory | Error(Out_of_memory,_) | Adaptive_error(Out_of_memory,_,_)->Result.Error(`Failure Ltl_isolation.Memory)
   | Error(Variable_limit,message) | Adaptive_error(Variable_limit,message,_)->Result.Error(`Failure(Ltl_isolation.Variable_limit message))
   | Error(Unsupported,message) | Adaptive_error(Unsupported,message,_)->Result.Error(`Failure(Ltl_isolation.Unsupported message)) in
 let local_profile ()=
   let read name fields=match Progress.destination name with
     | None->[]
     | Some file->
       (try match Yojson.Safe.from_file file with
         | `Assoc entries->List.filter(fun(key,_)->List.mem key fields)entries
         | _->[]
        with Sys_error _ | Yojson.Json_error _->[]) in
   `Assoc(read "progress.json" ["phase";"step";"variables";"fixedpoint_resumes"]) in
 let attempt ~round ~generation:version ~until id =
   let started=Unix.gettimeofday() in
   let property=Hashtbl.find rewritten id in
   let quotient=ctl_quotient version property in
   let selected,task=match quotient with None-> !reduced,property | Some(q,p)->q.Population.net,p in
   let invariants,bounds=context_certificates (Option.map fst quotient) in
   progress ~details:["id",`String id;"pass",`Int round;"budget_seconds",`Float(until-.started)]
     "properties" (Some(logic^"_cooperative_probe"));
   let outcome=execute_local run_context ~until ~cooperative_ctl:ctl ~invariants ~bounds selected [task] in
   let failure=match outcome with
     | Result.Ok _ | Result.Error `Refresh->None
     | Result.Error(`Failure why)->Some why in
   save(`Assoc["event",`String "cooperative_probe";"id",`String id;
     "generation",`Int version;"seconds",`Float(Unix.gettimeofday()-.started);
     "solved",`Bool(Hashtbl.mem answers id)]);
   if failure=Some Ltl_isolation.Memory then begin Gc.full_major();Robdds.C68MT.collect() end;
   (match failure,variable_fallback with
    | Some(Ltl_isolation.Variable_limit message),Some fallback when not !fallback_attempted->
      fallback_attempted:=true;
      let ids=pending() in
      (try
         let open Yojson.Safe.Util in
         let result=fallback (Some ids) (Error(Variable_limit,message)) in
         List.iter(fun(id,value)->if List.mem id ids then record id (to_bool value))
           (member "verdicts" result |> to_assoc)
       with Error((Variable_limit|Unsupported),_) | Adaptive_error((Variable_limit|Unsupported),_,_)->())
    | _->());
   refresh();failure in
 refresh();
 Option.iter(fun id->
   if not(Hashtbl.mem original id) then fail Invalid_input ("unknown focus property "^id);
   if List.mem id (pending ()) then
     let now=Unix.gettimeofday() in
     let until=min (start+.config.timeout) (now+.600.) in
     ignore(attempt ~round:0 ~generation:!generation ~until id))config.focus_property;
 (* Compatible properties share one in-process preparation and retain their
    fixed-point checkpoints between slices. Certified feedback requests a new
    preparation only after the current scheduling pass has unwound. *)
 let contexts ids =
   let select id =
     let property=Hashtbl.find rewritten id in
     match ctl_quotient !generation property with
     | None->None,property
     | Some (q,mapped)->Some q,mapped in
   let rec group = function
     | []->[]
     | (quotient,first)::rest->
       let same,others=List.partition(fun (peer,_)->Option.equal (==) quotient peer)rest in
       (quotient,first::List.map snd same)::group others in
   group (List.map select ids) in
 let deadline=start+.config.timeout in
 (* Leave a separate reserve for individual retries after shared contexts. *)
 let shared_deadline=Unix.gettimeofday()+.max 0. (deadline-.Unix.gettimeofday())*.0.6 in
 let solve_context ~until quotient queries =
   let version= !generation and started=Unix.gettimeofday() in
   let ids=List.map(fun (p:Property.t)->p.id)queries in
   let selected=Option.fold ~none:!reduced ~some:(fun q->q.Population.net)quotient in
   let invariants,bounds=context_certificates quotient in
   let details=["ids",`List(List.map(fun id->`String id)ids);"generation",`Int version;
     "places",`Int(Array.length selected.places);
     "transitions",`Int(Array.length selected.transitions);
     "budget_seconds",`Float(until-.started)] in
   progress ~details "properties" (Some(logic^"_shared_context"));
   save(`Assoc(("event",`String "context_start")::details));
   let result=execute_local run_context ~until ~cooperative_ctl:ctl ~invariants ~bounds selected queries in
   let outcome=match result with
     | Result.Ok _->"solved" | Result.Error `Refresh->"feedback"
     | Result.Error(`Failure Ltl_isolation.Time)->"time"
     | Result.Error(`Failure Ltl_isolation.Memory)->"memory"
     | Result.Error(`Failure _)->"error" in
   if outcome="memory" then begin Gc.full_major();Robdds.C68MT.collect() end;
   let worker=local_profile() in
   let solved,_unsolved=List.partition(Hashtbl.mem answers)ids in
   save(`Assoc(["event",`String "context_finished";"outcome",`String outcome;
     "seconds",`Float(Unix.gettimeofday()-.started);
     "solved",`List(List.map(fun id->`String id)solved);"worker",worker]@details));
   refresh () in
 let rec solve_contexts ids =
   check();
   let remaining=List.filter(fun id->not(Hashtbl.mem answers id))ids in
   let now=Unix.gettimeofday() in
   if now+.0.05<shared_deadline then match contexts remaining with
   | []->()
   | (quotient,queries)::_->
     let selected=List.map(fun (p:Property.t)->p.id)queries in
     let share=(shared_deadline-.now)*.float_of_int(List.length queries)/.float_of_int(List.length remaining) in
     let version= !generation in
     solve_context ~until:(now+.share) quotient queries;
     let next=if !generation<>version then pending()
       else List.filter(fun id->not(List.mem id selected))remaining in
     solve_contexts next in
 (* Probe every unresolved query before granting a long shared context.
    A successful probe immediately feeds the certified reduction loop. *)
 (
   let waiting=pending() in
   let now=Unix.gettimeofday() in
   let probe_deadline=now+.min (5.*.float_of_int(List.length waiting)) (max 0. (deadline-.now)*.0.15) in
   List.iteri(fun index id->
     refresh();
     let now=Unix.gettimeofday() in
     if not(Hashtbl.mem answers id) && now<probe_deadline then begin
       let share=(probe_deadline-.now)/.float_of_int(List.length waiting-index) in
       ignore(attempt ~round:0 ~generation:!generation ~until:(now+.min 5. share) id)
     end)waiting);
 let waiting=pending () in
 if List.exists(fun (_,queries)->List.length queries>1)(contexts waiting) then solve_contexts waiting;
 let missed=Ltl_isolation.schedule ~check ~deadline
   ~generation:(fun()-> !generation)
   ~pending ~attempt in
 if missed<>[] then begin
   match List.find_map(function _,Ltl_isolation.Error msg->Some msg | _->None)missed with
   | Some msg->fail Internal_error msg
   | None->
     if List.exists(fun (_,reason)->reason=Ltl_isolation.Time)missed then
       fail Timeout ("cooperative "^logic^" property time budget exhausted")
     else if List.exists(fun (_,reason)->reason=Ltl_isolation.Memory)missed then
       fail Out_of_memory ("cooperative "^logic^" property memory budget exhausted")
     else
       match List.find_map(function id,Ltl_isolation.Variable_limit msg->Some(id,msg) | _->None)missed with
       | Some(id,msg)->fail Variable_limit (id^": "^msg)
       | None->
         let id,message=List.find_map(function id,Ltl_isolation.Unsupported msg->Some(id,msg) | _->None)missed
           |>Option.get in
         fail Unsupported (id^": "^message)
 end;
 `Assoc["implementation",`String ("cooperative_"^logic);
   "states",`Null;"deadlocks",`Null;"variables",`Null;"nodes",`Null;"reachability_complete",`Bool false;
   "verdicts",`Assoc(List.map(fun (p:Property.t)->p.id,`Bool(Hashtbl.find answers p.id))input);
   "timings",`Assoc["properties",`Float(Unix.gettimeofday()-.started)]]

