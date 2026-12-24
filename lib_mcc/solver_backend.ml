open Status
open Solver_common
open Solver_backend_types
module Make (Retry_table : module type of Robdds.Table.Make(Symbolic.V)) = struct
let native_instance : (int * (module Bdd)) option ref=ref None
let active_backend=ref None
let saved_schema=ref None
let checkpoint_schema ()= !saved_schema


let native_backend (config:Config.t) =
     if config.diagnostics || config.profile_robdd_ops then Unix.putenv "ROBDD_C68MT_METRICS" "1";
     let budget=match Sys.getenv_opt "MCC_C68MT_NATIVE_LIMIT" with
      | Some size->Config.memory_bytes size
      | None->Config.memory_bytes config.memory / 4 * 3 in
     Unix.putenv "ROBDD_C68MT_MEMORY_LIMIT" (string_of_int budget);
     match !native_instance with
       | Some(workers,packed)->
         if workers<>config.workers then invalid_arg "C68MT workers changed during adaptive restart";
         packed
       | None->
         let module Native=Robdds.C68MT.Make(struct let workers=config.workers let segments=64 end)(Symbolic.V) in
         let packed=(module struct
           include Native
           let checkpoint=ref None
           let save_reached schema root closed=checkpoint:=Some(schema,root,closed); saved_schema:=Some schema
           let restore_reached schema=
             Option.bind !checkpoint (fun (old,root,_)->
               Option.bind (Symbolic.restart_mapping old schema) (fun (mapping,zeros)->
                 try Some(rename_with_zeros ~mapping ~zeros root) with Invalid_argument _->None))
           let restore_closed schema groups ~on_root=
             Option.bind !checkpoint (fun (old,_,closed)->
               Option.bind (Symbolic.restart_mapping old schema) (fun (mapping,zeros)->
                 let matched=Symbolic.match_block_checkpoints groups closed in
                 let by_epoch=Hashtbl.create 32 in
                 Array.iteri(fun index->
                   Option.iter(fun (c:t Symbolic.block_checkpoint)->
                     let indices=match Hashtbl.find_opt by_epoch c.epoch with
                       | None->[] | Some(_,indices)->indices in
                     Hashtbl.replace by_epoch c.epoch (c.root,index::indices)))matched;
                 let roots=Hashtbl.to_seq by_epoch |> List.of_seq
                   |> List.sort(fun (a,_) (b,_)->Int.compare a b) |> Array.of_list in
                 let publish i root=
                   let epoch,(_,indices)=roots.(i) in
                   List.iter(fun index->on_root index epoch root)indices in
                 try
                   ignore(rename_with_zeros_many ~on_root:publish ~mapping ~zeros
                     (Array.to_list(Array.map(fun (_, (root,_))->root)roots)));
                   Some ()
                 with Invalid_argument _->None))
           let checkpoint_schema ()=Option.map(fun(schema,_,_)->schema)!checkpoint
           let clear_checkpoint ()=checkpoint:=None;saved_schema:=None
         end : Bdd) in
         native_instance:=Some(config.workers,packed);packed


let solve ~auto_strategy_requested ~certified_predicates ~check ~coverability_verdicts ~early_enabled ~early_ltl ~generic_formula ~net ~parsed
  ~(persist:string -> Yojson.Safe.t -> unit) ~profile_events ~properties ~report_multispace ~stable_witnesses ~start
  ~state_space_proofs ~sum_cap ~table_checkpoint ~verified_fireability ~(with_history:Yojson.Safe.t -> Yojson.Safe.t)
  (config:Config.t) ~selection ~population ?multispace ?monotone
       ~(progress : ?details:(string * Yojson.Safe.t) list -> string -> string option -> unit) backend plan =
   let net=Option.fold ~none:net ~some:(fun p->p.Population.net)population in
   let proof_start=Unix.gettimeofday() in
   let bound_queries=lazy(match properties with
     | None->fail Invalid_input "--properties is required"
     | Some path->Property.bounds path) in
   let publish_bound id n=Progress.verdict (id,`String(Z.to_string n)) in
   let excluded_thresholds=ref [] in
   let exclude_threshold id threshold =
     let threshold=match List.assoc_opt id !excluded_thresholds with
       | None->threshold | Some previous->Z.min previous threshold in
     excluded_thresholds:=(id,threshold)::List.remove_assoc id !excluded_thresholds in
   let bound_values values=`Assoc(List.map(fun (id,n)->id,`String(Z.to_string n))values) in
   let bound_witnesses=match plan with
     | Symbolic.Reduced(reduction,_,_) when config.exam="UpperBounds"
          && Option.is_none population && not config.diagnostics && config.bounds="certified" ->
       progress "properties" (Some "upper_bound_witnesses");
       let queries=Lazy.force bound_queries in
       let ids=List.map fst queries in
       if List.length (List.sort_uniq String.compare ids)<>List.length ids then [] else
       let timeout=max 0. (config.timeout-.(Unix.gettimeofday()-.start)) in
       let certified=ref [] in
       let report proved=
         progress ~details:["upper_bounds",`Assoc[
           "queries",`Int(List.length queries);
           "certified_bounds",bound_values !certified;
           "unreachable_thresholds",bound_values !excluded_thresholds;
           "proved_queries",`Int proved]]
           "properties" (Some "upper_bound_witnesses") in
       let witnesses=Explicit.upper_bound_witnesses ~workers:config.workers ~timeout ~check ~on_result:publish_bound
         ~state_equation:early_enabled
         ~on_certified:(fun bounds->certified:=bounds;report 0)
         ~on_excluded:exclude_threshold net reduction queries in
       report (List.length witnesses);
       witnesses
     | _->[] in
   if config.exam="StableMarking" && not config.diagnostics && config.bounds="certified" then
     progress "properties" (Some "stable_marking_witnesses");
   let deadlock_proof,equation_witness=match plan with
     | Symbolic.Reduced(reduction,_,_) when config.exam="ReachabilityDeadlock"
          && (not early_enabled || Option.is_some generic_formula)
          && Option.is_none population && not config.diagnostics && config.bounds="certified" ->
       progress "properties" (Some "certified_deadlock_cover");
       (match Deadlock_proof.prove ~check net reduction with
        | None when early_enabled->
          (match Deadlock_proof.prove_with_constraints ~check ~timeout:2. net reduction with
           | Some proof->Some proof,None
           | None when generic_formula=None->
             let now=Unix.gettimeofday() in
             let deadline=now+.min 30. (max 0. (start+.config.timeout-.now)*.0.05) in
             progress "properties" (Some "deadlock_state_equation");
             Deadlock_proof.search_state_equation ~check ~deadline net reduction
           | None->None,None)
        | answer->answer,None)
     | _ -> None,None in
   let concrete_deadlock=match equation_witness with
   | Some _ as witness->witness
   | None when config.exam="ReachabilityDeadlock" && backend=Config.Table
        && Option.is_none deadlock_proof && Option.is_none population && Option.is_none generic_formula
        && not config.diagnostics && config.bounds="certified" ->
     progress "properties" (Some "concrete_deadlock_probe");
     let exception Probe_budget in
     let deadline=Unix.gettimeofday()+.5. in
     let check_probe ()=check();if Unix.gettimeofday()>=deadline then raise Probe_budget in
     (try Explicit.find_deadlock ~workers:config.workers ~check:check_probe ~samples:1024 ~steps:192 net
     with Probe_budget->None)
   | None->None in
   let direct_safety=match plan with
     | Symbolic.Reduced(reduction,_,_) when List.mem config.exam ["OneSafe";"QuasiLiveness"]
         && generic_formula=None && Option.is_none population && not config.diagnostics
         && config.bounds="certified" &&
           (config.exam<>"OneSafe" || not(Reduction.one_safe reduction)) ->
       progress "properties" (Some "backward_coverability");
       let timeout=min 120. (max 0. (config.timeout-.(Unix.gettimeofday()-.start))) in
       Explicit.direct_safety_or_quasi ~workers:config.workers ~timeout ~check net reduction ~one_safe:(config.exam="OneSafe")
     | _->None in
   match direct_safety,concrete_deadlock with
   | Some(answer,detail),_ ->
     let verdict=config.exam,`Bool answer in
     Progress.verdict verdict;
     let proof=match detail with
       | None->[]
       | Some(id,path)->["target",`String id;"firings",`List(List.map(fun id->`String id)path)] in
     with_history (`Assoc(selection @ [
       "implementation",`String "backward_coverability";"states",`Null;"deadlocks",`Null;"nodes",`Null;
       "variables",`Int(Z.to_int(Symbolic.required_variables plan));"reachability_complete",`Bool false;
       "verdicts",`Assoc[verdict];"proof",`Assoc(("kind",`String "backward_coverability")::proof);
       "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(proof_start-.parsed);
         "solve",`Float 0.;"properties",`Float(Unix.gettimeofday()-.proof_start)]]))
   | None,Some(transitions,markings)->
     Progress.verdict ("deadlock",`Bool true);
     with_history (`Assoc(selection @ [
       "implementation",`String "explicit_witness";"states",`Null;"deadlocks",`Null;"nodes",`Null;
       "verdicts",`Assoc["deadlock",`Bool true];"reachability_complete",`Bool false;
       "proof",`Assoc["kind",`String (if Option.is_some equation_witness
         then "state_equation_deadlock_witness" else "concrete_deadlock_witness")];
       "trace",deadlock_trace transitions markings;
       "variables",`Int(Z.to_int(Symbolic.required_variables plan));
       "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(proof_start-.parsed);
         "solve",`Float 0.;"properties",`Float(Unix.gettimeofday()-.proof_start);"count_exact",`Float 0.]]))
   | None,None->
   match Lazy.force stable_witnesses,deadlock_proof,plan with
   | None,None,Symbolic.Reduced(_,layout,stages)
     when bound_witnesses<>[] && List.length bound_witnesses=List.length(Lazy.force bound_queries) ->
     let certificate=List.rev_map(fun (id,(bound,path))->
       `Assoc["id",`String id;"bound",`String(Z.to_string bound);
         "firings",`List(List.map(fun (id,count)->
           `Assoc["transition",`String id;"count",`String(Z.to_string count)])path)])bound_witnesses in
     let verdicts=List.rev_map(fun (id,(bound,_))->id,`String(Z.to_string bound))bound_witnesses in
     let proof=match !excluded_thresholds with
       | []->["kind",`String "certified_bounds_with_firing_witnesses"]
       | thresholds->["kind",`String "upper_bounds_with_backward_coverability";
         "unreachable_thresholds",bound_values thresholds] in
     let finished=Unix.gettimeofday() in
     with_history (`Assoc(selection @ [
       "implementation",`Null;"states",`Null;"deadlocks",`Null;"nodes",`Null;
       "verdicts",`Assoc verdicts;"reachability_complete",`Bool false;"trace",`Null;
       "proof",`Assoc(proof@["witnesses",`List certificate]);
       "variables",`Int(Z.to_int layout.required);"state_variables",`Int(Z.to_int layout.state);
       "preparation",`Assoc(List.rev_map(fun (name,seconds)->name,`Float seconds)stages);
       "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(proof_start-.parsed);
         "solve",`Float 0.;"properties",`Float(finished-.proof_start);"count_exact",`Float 0.]]))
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
   (* The direct proofs above need the reduction, but never allocate a ROBDD. *)
   if Option.is_none multispace then
     Config.check_symbolic_variables (Symbolic.required_variables plan);
   let native=backend=Config.C68mt in
   if !active_backend<>Some backend then begin
     let leaving_native= !active_backend=Some Config.C68mt in
     native_instance:=None;table_checkpoint:=None;saved_schema:=None;
     if leaving_native then begin Gc.full_major();Robdds.C68MT.collect() end;
     active_backend:=Some backend
   end;
   let sample_bdd_progress=ref ignore in
   let packed,table_check,with_budget,table_details=if native then begin
     let packed=native_backend config in
     packed,check,(fun run->let(module Native:Bdd)=packed in Native.with_native_operation_check ~check run),(fun()->[])
   end else begin
     let module Table=Retry_table in
     let table_details ()=Progress.table_statistics (Table.statistics ()) (Table.memory_statistics ()) in
     let with_budget run=Progress.with_table_statistics table_details (fun () ->
       Table.with_budget ~on_sample:(fun()-> !sample_bdd_progress ())
         ~memory_used:(Property_schedule.memory_reader ()) ~memory:(Config.memory_bytes config.memory) ~check run) in
     (module struct
       include Table
       let with_native_operation_check=with_operation_check
       let save_reached schema root closed=table_checkpoint:=Some(schema,root,closed);saved_schema:=Some schema
       let restore_reached schema=
         Option.bind !table_checkpoint (fun (old,root,_)->
           Option.bind (Symbolic.restart_mapping old schema) (fun (mapping,zeros)->
             try Some(rename_with_zeros ~mapping ~zeros root) with Invalid_argument _->None))
       let restore_closed schema groups ~on_root=
         Option.bind !table_checkpoint (fun (old,_,closed)->
           Option.bind (Symbolic.restart_mapping old schema) (fun (mapping,zeros)->
             let matched=Symbolic.match_block_checkpoints groups closed in
             let by_epoch=Hashtbl.create 32 in
             Array.iteri(fun index->
               Option.iter(fun (c:t Symbolic.block_checkpoint)->
                 let indices=match Hashtbl.find_opt by_epoch c.epoch with
                   | None->[] | Some(_,indices)->indices in
                 Hashtbl.replace by_epoch c.epoch (c.root,index::indices)))matched;
             let roots=Hashtbl.to_seq by_epoch |> List.of_seq
               |> List.sort(fun (a,_) (b,_)->Int.compare a b) |> Array.of_list in
             let publish i root=
               let epoch,(_,indices)=roots.(i) in
               List.iter(fun index->on_root index epoch root)indices in
             try
               ignore(rename_with_zeros_many ~on_root:publish ~mapping ~zeros
                 (Array.to_list(Array.map(fun (_, (root,_))->root)roots)));
               Some ()
             with Invalid_argument _->None))
       let checkpoint_schema ()=Option.map(fun(schema,_,_)->schema)!table_checkpoint
       let clear_checkpoint ()=table_checkpoint:=None;saved_schema:=None
     end : Bdd),Table.checkpoint,with_budget,table_details
   end in
   let (module B : Bdd)=packed in
   let check=table_check in
   let profile_phase=ref ("prepare",None) in
   let progress ?(details=[]) phase step=
     profile_phase:=(phase,step);
     progress ~details:(details @ table_details ()) phase step in
   let prepare_progress step=progress "prepare" (Some step) in
   let module Symbolic_run = Solver_symbolic.Make(B) in
   let run = Symbolic_run.run ~auto_strategy_requested ~backend ~bound_queries ~bound_witnesses ~certified_predicates ~check ~config ~coverability_verdicts ~early_enabled ~early_ltl ~generic_formula ~monotone ~multispace ~native ~net ~parsed ~persist ~plan ~population ~prepare_progress ~profile_events ~profile_phase ~progress ~properties ~publish_bound ~report_multispace ~sample_bdd_progress ~selection ~start ~state_space_proofs ~sum_cap ~table_checkpoint ~table_details ~verified_fireability ~with_history
   in
   try Robdds.C68MT.with_deadline
     ~seconds:(max 0. (start+.config.timeout-.Unix.gettimeofday()))
     (fun()->with_budget run)
   with Robdds.C68MT.Deadline_exceeded->Status.fail Status.Timeout "native operation deadline exceeded"
end
