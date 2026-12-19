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

let isolated_ltl ~executable ~check ~start ~progress ~guard_seeds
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
 let record id answer =
   let p=Hashtbl.find original id in
   if not(Hashtbl.mem answers id) then begin
     Hashtbl.add answers id answer;
     Progress.verdict(id,`Bool answer);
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
     "properties" (Some(logic^"_isolated_schedule")) in
 let memory=Config.memory_bytes config.memory in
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
 let attempt ~round ~generation:version ~until id =
   let started=Unix.gettimeofday() in
   let property=Hashtbl.find rewritten id in
   let quotient=ctl_quotient version property in
   let quotient_details=match quotient with
     | None->[]
     | Some (q,_)->["quotient",`Assoc[
       "source_places",`Int(Array.length (!reduced).places);
       "source_transitions",`Int(Array.length (!reduced).transitions);
       "places",`Int(Array.length q.Population.net.places);
       "transitions",`Int(Array.length q.net.transitions)]] in
   let common=["id",`String id;"round",`Int round;"generation",`Int version;
     "budget_seconds",`Float(until-.started)] @ quotient_details in
   progress ~details:common "properties" (Some(logic^"_isolated "^id));
   save(`Assoc(("event",`String "start")::common));
   let outcome,worker=Ltl_isolation.with_directory(fun directory->
     let file name=Filename.concat directory name in
     let selected,task=match quotient with
       | None-> !reduced,property
       | Some(q,mapped)->q.Population.net,mapped in
     let invariants,bounds=context_certificates (Option.map fst quotient) in
     let response=match run_temporal_worker ~executable ~check ~until ~memory ~directory
       ~id ~generation:version ~invariants ~bounds ~config selected [task] with
       | Result.Error failure->Result.Error failure
       | Result.Ok status->
         (try
            let result=Yojson.Safe.from_file (file "stdout") in
            (match status,ltl_worker_status ~id ~generation:version result with
             | Unix.WEXITED 0,(Result.Ok _ as answer)->answer
             | _,Result.Error failure->Result.Error failure
             | _->Result.Error(Ltl_isolation.Error "isolated solver exited after emitting a verdict"))
          with Sys_error _ | Yojson.Json_error _ | Yojson.Safe.Util.Type_error _->
            Result.Error(Ltl_isolation.Error "isolated LTL worker produced no valid result")) in
     let order=try
       let open Yojson.Safe.Util in
       match Yojson.Safe.from_file(file "auto-strategy-history.json") with
       | `List (entry::_)->member "variable_order" (member "layout" (member "encoding_analysis" entry))
       | _->`Null
     with Sys_error _ | Yojson.Json_error _ | Yojson.Safe.Util.Type_error _->`Null in
     let artifact name =
       try Yojson.Safe.from_file(file name)
       with Sys_error _ | Yojson.Json_error _->`Null in
     let certificates=[
       "certified_domain",artifact "certified-domain.json";
       "certified_domain_application",artifact "certified-domain-application.json"] in
     let worker=try
       let state=Yojson.Safe.from_file(file "ltl-profile.json") in
       let open Yojson.Safe.Util in
       `Assoc(["current",member "current" state;"preparation",member "preparation" state;"variable_order",order] @ certificates)
     with Sys_error _ | Yojson.Json_error _->
       (try
          let state=Yojson.Safe.from_file(file "progress.json") in
          let open Yojson.Safe.Util in
          `Assoc(["phase",member "phase" state;"step",member "step" state;
            "variables",member "variables" state;"variable_order",order] @ certificates)
        with Sys_error _ | Yojson.Json_error _->`Assoc certificates) in
     response,worker) in
   let status,reason=match outcome with
     | Result.Ok _->"solved",[]
     | Result.Error Ltl_isolation.Time->"time",[]
     | Result.Error Ltl_isolation.Memory->"memory",[]
     | Result.Error(Ltl_isolation.Variable_limit message)->"variable_limit",["message",`String message]
     | Result.Error(Ltl_isolation.Unsupported message)->"unsupported",["message",`String message]
     | Result.Error(Ltl_isolation.Error message)->"error",["message",`String message] in
   Option.iter(fun (answer,trace)->record id answer;reuse_trace trace;refresh())(Result.to_option outcome);
   save(`Assoc(["event",`String status;"seconds",`Float(Unix.gettimeofday()-.started);
     "worker",worker] @ reason @ common));
   (match outcome,quotient,variable_fallback with
    | Result.Error(Ltl_isolation.Variable_limit message),None,Some fallback when not !fallback_attempted->
      fallback_attempted:=true;
      let ids=pending () and rejected=Error(Variable_limit,message) in
      progress ~details:["id",`String id;"message",`String message] "prepare" (Some "isolated_variable_limit_fallback");
      (try
         let open Yojson.Safe.Util in
         let result=fallback (Some ids) rejected in
         List.iter(fun (id,value)->
           if List.mem id ids then record id (to_bool value))(member "verdicts" result |>to_assoc);
         refresh ()
       with Error((Variable_limit | Unsupported),_) | Adaptive_error((Variable_limit | Unsupported),_,_)->())
    | _->());
   match outcome with Result.Ok _->None | Result.Error failure->Some failure in
 refresh();
 Option.iter(fun id->
   if not(Hashtbl.mem original id) then fail Invalid_input ("unknown focus property "^id);
   if List.mem id (pending ()) then
     let now=Unix.gettimeofday() in
     let until=min (start+.config.timeout) (now+.600.) in
     ignore(attempt ~round:0 ~generation:!generation ~until id))config.focus_property;
 (* A context owns its ROBDD manager and runs the existing property scheduler
    inside one isolated process. Only compatible queries share that process.
    Refresh the certified model between contexts, after publishing any new verdicts. *)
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
 let shared_timeouts=Hashtbl.create 16 in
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
   let outcome,worker=Ltl_isolation.with_directory(fun directory->
     let open Yojson.Safe.Util in
     let read name =
       try Yojson.Safe.from_file(Filename.concat directory name)
       with Sys_error _ | Yojson.Json_error _->`Null in
     let accept result =
       match member "result" result with
       | `Assoc fields->
         (match List.assoc_opt "verdicts" fields with
          | Some(`Assoc verdicts)->
            List.iter(function id,`Bool answer when List.mem id ids->record id answer | _->())verdicts
          | _->())
       | _->() in
     let profile_fields name fields =
       match read name with
       | `Assoc entries->List.filter(fun (key,_)->List.mem key fields)entries
       | _->[] in
     let worker_profile ()=`Assoc(
       profile_fields "progress.json" ["phase";"step";"variables";"fixedpoint_operator";
         "fixedpoint_iteration";"fixedpoint_resolution";"fixedpoint_resumes"] @
       profile_fields "ltl-profile.json" ["current";"completed";"recovery"]) in
     let collect ()=match read "partial-result.json" with
       | `Assoc _ as result->accept result
       | _->() in
     let next_profile=ref started in
     let on_progress ()=
       collect ();
       let now=Unix.gettimeofday() in
       if now>= !next_profile then begin
         next_profile:=now+.5.;
         let current=`Assoc(["event",`String "context_running";"worker",worker_profile ()]@details) in
         profile ~details:["current",current;"attempts",`List(List.rev !history)]
           "properties" (Some(logic^"_isolated_schedule"))
       end in
     let cooperative_ctl=ctl && Option.is_none quotient && List.length queries>1 in
     let worker=run_temporal_worker ~executable ~check ~until ~memory ~directory ~on_progress ~cooperative_ctl
       ~id:"shared-context" ~generation:version ~invariants ~bounds ~config selected queries in
     collect ();
     let result=match read "stdout" with `Assoc _ as result->result | _->`Assoc [] in
     let outcome=match worker with
       | Result.Error Ltl_isolation.Time->"time"
       | Result.Error Ltl_isolation.Memory->"memory"
       | Result.Ok(Unix.WEXITED 0) when member "status" result=`String "SOLVED" &&
            member "id" result=`String "shared-context" && member "generation" result=`Int version->
         accept result;
         (match member "result" result |> member "ltl" with
          | `Assoc _ as ltl->
            (match member "counterexamples" ltl with
             | `Assoc traces->List.iter(fun (id,trace)->if List.mem id ids then reuse_trace trace)traces
             | _->())
          | _->());
         if List.for_all(Hashtbl.mem answers)ids then "solved" else "error"
       | Result.Ok _->
         (match member "status" result with
          | `String "TIMEOUT" when Unix.gettimeofday()>=until-.0.5->"time"
          | `String "OUT_OF_MEMORY"->"memory"
          | `String "UNSUPPORTED"->"unsupported"
          | _->"error")
       | Result.Error _->"error" in
     outcome,worker_profile ()) in
   let solved,unsolved=List.partition(Hashtbl.mem answers)ids in
   save(`Assoc(["event",`String "context_finished";"outcome",`String outcome;
     "seconds",`Float(Unix.gettimeofday()-.started);
     "solved",`List(List.map(fun id->`String id)solved);"worker",worker]@details));
   if outcome="time" then List.iter(fun id->Hashtbl.replace shared_timeouts id ())unsolved;
   refresh () in
 let rec solve_contexts ids =
   check();
   let remaining=List.filter(fun id->not(Hashtbl.mem answers id))ids in
   let now=Unix.gettimeofday() in
   if now+.0.05<deadline then match contexts remaining with
   | []->()
   | (quotient,queries)::_->
     let selected=List.map(fun (p:Property.t)->p.id)queries in
     let share=(deadline-.now)*.float_of_int(List.length queries)/.float_of_int(List.length remaining) in
     solve_context ~until:(now+.share) quotient queries;
     solve_contexts (List.filter(fun id->not(List.mem id selected))remaining) in
 let waiting=pending () in
 if List.exists(fun (_,queries)->List.length queries>1)(contexts waiting) then solve_contexts waiting;
 let missed=Ltl_isolation.schedule ~check ~deadline
   ~generation:(fun()-> !generation)
   ~pending:(fun()->List.filter(fun id->not(Hashtbl.mem shared_timeouts id))(pending ())) ~attempt in
 let missed=missed @ List.filter_map(fun id->
   if Hashtbl.mem shared_timeouts id then Some(id,Ltl_isolation.Time) else None)(pending ()) in
 if missed<>[] then begin
   match List.find_map(function _,Ltl_isolation.Error msg->Some msg | _->None)missed with
   | Some msg->fail Internal_error msg
   | None->
     if List.exists(fun (_,reason)->reason=Ltl_isolation.Time)missed then
       fail Timeout ("isolated "^logic^" property time budget exhausted")
     else if List.exists(fun (_,reason)->reason=Ltl_isolation.Memory)missed then
       fail Out_of_memory ("isolated "^logic^" property memory budget exhausted")
     else
       match List.find_map(function id,Ltl_isolation.Variable_limit msg->Some(id,msg) | _->None)missed with
       | Some(id,msg)->fail Variable_limit (id^": "^msg)
       | None->
         let id,message=List.find_map(function id,Ltl_isolation.Unsupported msg->Some(id,msg) | _->None)missed
           |>Option.get in
         fail Unsupported (id^": "^message)
 end;
 `Assoc["implementation",`String ("isolated_"^logic);
   "states",`Null;"deadlocks",`Null;"variables",`Null;"nodes",`Null;"reachability_complete",`Bool false;
   "verdicts",`Assoc(List.map(fun (p:Property.t)->p.id,`Bool(Hashtbl.find answers p.id))input);
   "timings",`Assoc["properties",`Float(Unix.gettimeofday()-.started)]]

