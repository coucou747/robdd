open Symbolic_layout

module Make (B : Robdds.Intf.S with type var = int) = struct
  open B
  open Symbolic_model.Make(B)
  open Symbolic_arithmetic.Make(B)
  open Symbolic_image.Make(B)
  let shortcut_node_limit=100_000
  let shortcut_work_limit=100_000
  let block_power_work_limit=500_000

  let default_shortcut_budget run =
    try run() with Out_of_memory->Gc.full_major();None

  let relation_powers ~check ~and_exists_bounded ~shortcut_budget ~variable_limit
      ~power_count ~union model sequence =
    let work_limit=if union then block_power_work_limit else shortcut_work_limit in
    let limited set left right =
      check();
      and_exists_bounded ~work:work_limit set left right in
    let keep_small = function
      | Some diagram when count_nodes diagram<=shortcut_node_limit -> Some diagram
      | _ -> None in
    (* Only the written variables need three coordinates for composition.
       Read-only variables keep a single coordinate in every frame. *)
    let writes=VarsSet.from_list (List.concat_map (fun event -> event.write_set) sequence) in
    let variables=List.length model.vars + 2 * VarsSet.cardinal writes in
    if variables>variable_limit || VarsSet.is_empty writes then None else begin
      let offset=ref 0 in
      let slots=List.map (fun v ->
        let x= !offset in
        if VarsSet.mem v writes then begin
          offset:=x+3;
          v,(x,x+1,x+2)
        end else begin
          offset:=x+1;
          v,(x,x,x)
        end) model.vars in
      let map mapping=VarsMap.from_list (List.map mapping slots) in
      let changed=List.filter (fun (_,(x,y,_)) -> x<>y) slots in
      let changed_map mapping=VarsMap.from_list (List.map mapping changed) in
      let old_to_first=map (fun (v,(x,_,_)) -> v,x) in
      let old_to_second=map (fun (v,(_,y,_)) -> v,y) in
      let to_later=VarsMap.from_list (List.concat_map (fun (_,(x,y,z)) -> [x,y;y,z]) changed) in
      let third_to_second=changed_map (fun (_,(_,y,z)) -> z,y) in
      let second_to_old=map (fun (v,(_,y,_)) -> y,v) in
      let variable_set select=VarsSet.from_list (List.map (fun (_,slot) -> select slot) changed) in
      let first=variable_set (fun (x,_,_) -> x) in
      let middle=variable_set (fun (_,y,_) -> y) in
      let compose a b = shortcut_budget(fun()->
        limited middle a (rename_variables to_later b)
        |> Option.map (rename_variables third_to_second) |> keep_small) in
      let image states relation = shortcut_budget(fun()->
        limited first (rename_variables old_to_first states) relation
        |> Option.map (rename_variables second_to_old) |> keep_small) in
      let relation_of_event event = shortcut_budget(fun()->
        let written=VarsSet.from_list event.write_set in
        let identity=all (List.filter_map (fun (v,(x,y,_)) ->
          if VarsSet.mem v written then None else Some (equal_var x y)) changed) in
        let relational_update movement =
          let moved mapping v=Option.value ~default:v (VarsMap.find_opt v mapping) in
          let pairs=List.concat_map (fun (v,(x,y,_)) ->
            let source=moved movement.enter_source v in
            if VarsSet.mem source movement.source then [source,x;moved movement.enter_target v,y]
            else [source,x]) slots in
          let update=rename_variables (VarsMap.from_list pairs) (Deferred.force event.relation) in
          if not(Config.local_relation model.config) then Some update else
          let guard=rename_variables old_to_first event.guard in
          let no_overflow=rename_variables old_to_first (not' event.overflow) in
          Option.bind (limited VarsSet.empty guard no_overflow)
            (fun condition -> limited VarsSet.empty condition update) in
        let update=match event.update with
          | Simple update ->
            limited VarsSet.empty (rename_variables old_to_first update.condition)
              (rename_variables old_to_second update.assigned)
          | Local_relation movement ->relational_update movement
          | Mixed update->
            Option.bind (relational_update update.movement) (fun relation->
              limited VarsSet.empty relation (rename_variables old_to_second update.fixed_values)) in
        Option.bind update (fun relation -> limited VarsSet.empty relation identity)
        |> keep_small) in
      let combine a b=
        if union then shortcut_budget(fun()->
          limited VarsSet.empty (not' a) (not' b) |> Option.map not' |> keep_small)
        else compose a b in
      let relation=match sequence with
        | [] -> None
        | first::rest ->
          List.fold_left (fun left event ->
            Option.bind left (fun left ->
              Option.bind (relation_of_event event) (combine left)))
            (relation_of_event first) rest in
      let rec powers acc left depth =
        if depth>=power_count then acc else
        match compose left left with
        | Some next when not (equals next f || equals next left) ->
          powers (next::acc) next (depth+1)
        | _ -> acc in
      match relation with
      | Some relation when not (equals relation f) ->
        let jumps=powers [relation] relation 1 in
        if List.length jumps<2 then None else Some(image,jumps,variables)
      | _ -> None
    end

  let make_loop_shortcuts ~check ~and_exists_bounded
      ?(shortcut_budget=default_shortcut_budget) ?(variable_limit=Config.variable_capacity Config.C68mt) model =
    match model.reduction with
    | None -> []
    | Some reduction ->
      let events=Hashtbl.create (Array.length model.events) in
      Array.iter (fun event -> Hashtbl.add events event.id event) model.events;
      Loop_candidates.find ~check model.net reduction
      |> List.filter_map(fun (candidate:Loop_candidates.t)->
        let sequence=List.map(fun i->Hashtbl.find events model.net.transitions.(i).id)
          candidate.transitions in
        try
          match relation_powers ~check ~and_exists_bounded ~shortcut_budget ~variable_limit
              ~power_count:candidate.power_count ~union:false model sequence with
          | None->None
          | Some(image,jumps,variables)->
            let transitions=List.map(fun event->event.id)sequence in
            let shortcut={transitions;max_repetitions=1 lsl (List.length jumps-1);variables} in
            model.metrics.loop_shortcuts<-shortcut::model.metrics.loop_shortcuts;
            Some(image,jumps,ref false)
        with Out_of_memory->None)

  let metrics_json model =
    let m=model.metrics in
    let simple=Array.fold_left(fun n e->match e.update with Simple _->n+1 | _->n)0 model.explore_events in
    `Assoc(["symbolic_images",`Int m.images;"symbolic_skipped_images",`Int m.skipped_images;
      "symbolic_preimages",`Int m.preimages;"rounds",`Int m.rounds;
      "overflow_predicates",`Int m.overflow_predicates;
      "overflow_static_pruned",`Int m.overflow_static_pruned;
      "pending_peak_batches",`Int m.queue_peak;"batch_merges",`Int m.merges;
      "intermediate_peak_decision_nodes",(if model.config.diagnostics then `Int m.peak_nodes else `Null);
      "intermediate_node_seconds",`Float m.node_seconds;
      "simple_events",`Int simple;"relational_events",`Int(Array.length model.explore_events-simple);
      "event_groups",`Int(Array.length model.event_groups);
      "loop_shortcut_images",`Int m.shortcut_images;
      "loop_shortcut_variables",(match m.loop_shortcuts with
          | [] -> `Null
          | shortcuts -> `Int (List.fold_left (fun largest s -> max largest s.variables) 0 shortcuts));
      "loop_shortcuts",`List(List.rev_map (fun shortcut ->
          `Assoc["transitions",`List(List.map (fun id -> `String id) shortcut.transitions);
                 "max_repetitions",`Int shortcut.max_repetitions;
                 "variables",`Int shortcut.variables]) m.loop_shortcuts);
     "assignment_fusion",assignment_fusion_json model;
      "relation_groups",(match model.relation_partitions with None->`Null | Some groups->`Int(List.length groups))]
      @ block_power_metrics model)
  let block_transition_ids model =
    Array.map(fun events->Array.to_list events |> List.concat_map(fun event->event.provenance))model.event_groups

  let explore ?(check=(fun()->())) ?(on_round=fun _ -> ()) ?(on_states=fun _ -> ())
      ?on_frontier ?on_bound_exceeded ?profile ?and_exists_bounded
      ?resume ?(resume_verified=false) ?resume_closed ?on_reached ?on_verified ?on_block_closed ?intersects ?close_below
      ?saturation_budget
      ?(shortcut_budget=default_shortcut_budget) ?(shortcut_variable_limit=Config.variable_capacity Config.C68mt) model =
    let saturation_budget=Option.value ~default:shortcut_budget saturation_budget in
    let visit states=on_states states;observe model states in
    let measure_overflow f=measure_bfs profile (fun p->p.overflow_checks) f in
    (* Every strategy presents monotonically accumulated states or disjoint
       frontier batches here. Checking an already checked marking against all
       overflow guards at every block-closure sub-round is redundant. *)
    let checked_overflow_states=ref f and incremental_overflow=ref true in
    let overflow_report=Option.map(fun callback witness->
      callback witness;
      (* A caller that accepts an overflow may have changed the usable bounds. *)
      incremental_overflow:=false)on_bound_exceeded in
    let tick states=check();
      let candidates=if !incremental_overflow then states &&& not' !checked_overflow_states else states in
      if not(equals f candidates) then begin
        measure_overflow (fun()->check_overflow ~check ?profile ?intersects ?on_bound_exceeded:overflow_report model candidates);
        if !incremental_overflow then
          checked_overflow_states:= !checked_overflow_states ||| candidates
      end;
      visit states in
    let round ()=model.metrics.rounds<-model.metrics.rounds+1;on_round model.metrics.rounds in
    let filter states known=measure_bfs profile (fun p->p.frontier_filter)
      (fun()->states &&& not' known) in
    let apply ?exclude event states=
      let project=match exclude,event.update,model.and_exists_assign_except with
        | Some known,Simple update,Some project->Some(fun()->
          model.metrics.images<-model.metrics.images+1;
          project (VarsSet.from_list update.overwritten) states update.condition update.assigned known)
        | _->None in
      let image ()=match project with Some compute->compute ()|None->image model event states in
      let compute ()=measure_bfs profile (fun p->p.local_images) (fun()->
        if event.same_write_union then measure_bfs profile (fun p->p.same_write_images)
          (fun()->image ())
        else image ()) in
      let result=match profile with
        | None->compute ()
        | Some p->
          let previous=p.active_image in
          p.active_image<-Some event.id;
          Fun.protect ~finally:(fun()->p.active_image<-previous) compute in
      observe model result;
      match project,exclude with None,Some known->filter result known|_->result in
    let close_group states events =
      let rec loop old=round();tick old;
        let next=old ||| grouped model.config.group (fun e->apply e old)(Array.to_list events) in
        if equals old next then old else loop next in loop states in
    match model.config.strategy with
    | "block-delta" ->
      let reached=ref(Option.fold ~none:model.initial ~some:(fun seed->model.initial ||| seed)resume) in
      (* Every successor from a watermark is already in the committed
         reachable set. The watermark itself need not be closed. *)
      let closed=Array.make (Array.length model.event_groups) f in
      let epoch=ref 0 and resume_index=ref 0 in
      let local=Config.local_relation model.config && Option.is_some model.reduction in
      let can_resume=resume_verified && Option.is_some resume && local in
      let transition_ids=Option.map(fun _->block_transition_ids model)on_block_closed in
      let report_closed index stamp states=
        Option.iter(fun report->report index (Option.get transition_ids).(index) stamp states)on_block_closed in
      Option.iter(fun watermarks->
        if can_resume && Array.length watermarks=Array.length closed then
          Array.iteri(fun index ->function
            | None->()
            | Some(stamp,states)->
              closed.(index)<-states;
              if stamp> !epoch then begin epoch:=stamp;resume_index:=index end;
              if not(equals states f) then report_closed index stamp states)watermarks)resume_closed;
      let mark_closed index states =
        if not(equals closed.(index) states) then begin
          closed.(index)<-states;
          if local && !incremental_overflow && Option.is_some on_block_closed then begin
            incr epoch;
            report_closed index !epoch states
          end
        end in
      let check_successor=if local then
        overflow_after_image ~check ?profile ?intersects ?on_bound_exceeded:overflow_report model
        else fun ?shortcut:_ _ _->() in
      let check_states states=measure_overflow(fun()->
        check_overflow ~check ?profile ?intersects ?on_bound_exceeded:overflow_report model states) in
      let planning_seconds=ref 0. in
      let planning_limit=min 60. (model.config.timeout*.0.05) in
      let suffix_failures=Array.make (Array.length model.event_groups) 0 in
      let suffix_failed_seconds=ref 0. in
      let suffix_failure_limit=min 120. (model.config.timeout*.0.05) in
      let highest=List.fold_left max 0 model.vars in
      let checkpoint states=Option.iter(fun save->save states)on_reached in
      let verified states=if local && !incremental_overflow then
        Option.iter(fun save->save states)on_verified in
      let commit states=reached:=states;checkpoint states;verified states in
      checkpoint !reached;
      (* The caller may retain a fully checked set across a compatible bound
         increase. Its committed states include the initial marking. *)
      if not can_resume then check_states !reached;
      verified !reached;
      let close index events =
        check();
        let productive=ref 0 and considered=ref false and powers=ref None in
        let sequence=Array.to_list events in
        let level=Array.fold_left(fun high event->max high event.level) 0 events in
        let suffix_eligible=local && highest-max 5 level>=8 in
        let tried_suffix=ref false in
        let writer=lazy(
          let event=List.hd sequence in
          let write_set=List.concat_map(fun e->e.write_set)sequence |> List.sort_uniq Int.compare in
          {event with write_set}) in
        let finish_extra next extra =
          try
            if !incremental_overflow then
              measure_overflow(fun()->check_successor ~shortcut:true (Lazy.force writer) extra)
            else check_states extra
          with Bound.Overflow _ as error->checkpoint next;raise error in
        let saturate delta =
          match close_below with
          | Some close_below when suffix_eligible && !productive>0 && not !tried_suffix &&
                                  suffix_failures.(index)<2 && !suffix_failed_seconds<suffix_failure_limit->
            tried_suffix:=true;
            model.metrics.suffix_probes<-model.metrics.suffix_probes+1;
            let close ~check:check_slice root =
              let rec loop reached pending =
                check_slice();check();
                let successors=grouped model.config.group (fun event->
                  check_slice();image model event pending) sequence in
                let fresh=successors &&& not' reached in
                if equals fresh f then reached else loop (reached ||| fresh) fresh in
              loop root root in
            let started=Unix.gettimeofday() in
            let result=measure_bfs profile (fun p->p.suffix_saturation) (fun()->
              saturation_budget(fun()->
                match close_below ~level ~close delta with
                | None->None
                | Some(closed,calls,hits)->
                  model.metrics.suffix_closures<-model.metrics.suffix_closures+calls;
                  model.metrics.suffix_cache_hits<-model.metrics.suffix_cache_hits+hits;
                  let extra=closed &&& not' !reached in
                  let next= !reached ||| extra in
                  finish_extra next extra;
                  Some next)) in
            (match result with
             | None->
               suffix_failed_seconds:= !suffix_failed_seconds+.(Unix.gettimeofday()-.started);
               suffix_failures.(index)<-suffix_failures.(index)+1;None
             | Some next->
               model.metrics.suffix_successes<-model.metrics.suffix_successes+1;
               suffix_failures.(index)<-0;Some next)
          | _->None in
        let boost fresh known =
          match and_exists_bounded with
          | Some bounded when local && not(equals fresh f)->
            if not !considered && !productive>=2 && !planning_seconds<planning_limit then begin
              considered:=true;
              model.metrics.block_power_probes<-model.metrics.block_power_probes+1;
              let started=Unix.gettimeofday() in
              let plan=relation_powers ~check ~and_exists_bounded:bounded ~shortcut_budget
                ~variable_limit:shortcut_variable_limit ~power_count:5 ~union:true model sequence in
              planning_seconds:= !planning_seconds+.(Unix.gettimeofday()-.started);
              Option.iter(fun (image,jumps,_)->
                model.metrics.block_power_plans<-model.metrics.block_power_plans+1;
                let count=List.length jumps-1 in
                model.metrics.block_power_max<-max model.metrics.block_power_max (1 lsl count);
                powers:=Some(image,List.take count jumps))plan
            end;
            let bounded_and a b=bounded ~work:block_power_work_limit VarsSet.empty a b in
            let merge a b=shortcut_budget(fun()->bounded_and (not' a) (not' b) |> Option.map not') in
            let rec try_powers image = function
              | [] -> powers:=None;fresh,known
              | power::rest as remaining->
                model.metrics.block_power_images<-model.metrics.block_power_images+1;
                let extra=Option.bind (image fresh power) (fun endpoint->
                  shortcut_budget(fun()->bounded_and endpoint (not' known))) in
                let result=Option.bind extra (fun extra->
                  if equals extra f then None else
                  Option.bind (merge fresh extra) (fun delta->
                    Option.bind (merge known extra) (fun reached->
                      let safe=shortcut_budget(fun()->
                        finish_extra reached extra;
                        Some extra) in
                      Option.map(fun _->delta,reached)safe))) in
                (match result with
                 | None->try_powers image rest
                 | Some result->
                   powers:=Some(image,remaining);
                   model.metrics.block_power_hits<-model.metrics.block_power_hits+1;
                   result) in
            (match !powers with None->fresh,known | Some(image,jumps)->try_powers image jumps)
          | _->fresh,known in
        let rec advance delta =
          if not(equals delta f) then begin
            if not local || not !incremental_overflow then check_states delta;
            match saturate delta with
            | Some next->round();commit next;mark_closed index next;visit next
            | None->
              round();visit !reached;
              let old= !reached in
              let fresh=grouped model.config.group (fun event->
                check();
                let successor=apply ~exclude:old event delta in
                if local && !incremental_overflow then begin
                  try measure_overflow(fun()->check_successor event successor)
                  with Bound.Overflow _ as error->
                    Option.iter(fun save->
                      save old;
                      Option.iter(fun bounded->
                        Option.iter save (shortcut_budget(fun()->
                          bounded ~work:block_power_work_limit VarsSet.empty (not' old) (not' successor)
                          |> Option.map not')))and_exists_bounded)on_reached;
                    raise error
                end;
                successor)sequence in
              if not(equals fresh f) then incr productive;
              let known=measure_bfs profile (fun p->p.unions) (fun()->old ||| fresh) in
              (* Every endpoint is reachable by real firings. Keep processing
                 ordinary images of all new states, including the endpoints. *)
              let delta,next=measure_bfs profile (fun p->p.block_powers) (fun()->boost fresh known) in
              commit next;
              mark_closed index old;
              advance delta
          end in
        if not(equals !reached closed.(index)) then begin
          advance (filter !reached closed.(index));
          mark_closed index !reached
        end in
      let rec sweep start =
        let old= !reached in
        let count=Array.length model.event_groups in
        (* Continue near the most recently processed block before revisiting
           earlier blocks. Every sweep still covers every block. *)
        for offset=0 to count-1 do
          let index=(start+offset) mod count in
          close index model.event_groups.(index)
        done;
        if equals old !reached then old else sweep 0 in
      visit !reached;
      (match model.phase_components with
       | None->sweep !resume_index
       | Some components->
         (* Certified independent phase components commute, including
            shared outputs that only accumulate tokens. Finish one
            component and release its watermarks. The common state root
            preserves correlations in the incoming set. *)
         List.iter(fun(first,past)->
           let rec close_component ()=
             let old= !reached in
             for index=first to past-1 do close index model.event_groups.(index) done;
             if not(equals old !reached) then close_component () in
           close_component ();
           for index=first to past-1 do closed.(index)<-f done)components;
         !reached)
    | "hierarchical-closure"->
      let levels=Array.to_list model.image_events |> List.map(fun e->e.level) |> List.sort_uniq Int.compare |> Array.of_list in
      let buckets=Array.map(fun level->Array.to_list model.image_events |> List.filter(fun e->e.level=level))levels in
      let rec close k states=round();tick states;
        if k<0 then states else
        let lower=close(k-1)states in
        let next=lower ||| grouped model.config.group(fun e->apply e lower)buckets.(k) in
        if equals lower next then lower else close k next in
      close(Array.length levels-1)model.initial
    | "block-closure" when Config.local_relation model.config && Option.is_some model.reduction->
      (* Every source has already passed the overflow check. An image only
         needs to retest predicates reading its writes, on newly seen states. *)
      let check_successor=overflow_after_image ~check ?profile ?intersects ?on_bound_exceeded:overflow_report model in
      let close_block states events =
        let rec loop old =
          round();
          if !incremental_overflow then begin check();visit old end else tick old;
          let next=old ||| grouped model.config.group (fun event->
            let successor=apply event old in
            if !incremental_overflow then measure_overflow(fun()->
              check_successor event (successor &&& not' old));
            successor)(Array.to_list events) in
          if equals old next then old else loop next in
        loop states in
      let rec loop old =
        round();
        if !incremental_overflow then begin check();visit old end else tick old;
        let next=Array.fold_left close_block old model.event_groups in
        if equals old next then old else loop next in
      measure_overflow(fun()->check_overflow ~check ?profile ?intersects ?on_bound_exceeded:overflow_report model model.initial);
      loop model.initial
    | "block-closure"->
      let rec loop old=round();tick old;
        let next=Array.fold_left close_group old model.event_groups in
        if equals old next then old else loop next in loop model.initial
    | "chaining" when Config.local_relation model.config->
      (* Every state in reached has been checked. An image can only change a
         predicate that reads a bit written by its event. *)
      let incremental=ref true in
      let report=Option.map(fun callback witness->
          callback witness;
          (* A caller that accepts an overflow can no longer use this invariant. *)
          incremental:=false)on_bound_exceeded in
      let check_successor=overflow_after_image ~check ?profile ?intersects ?on_bound_exceeded:report model in
      let before states =
        check();
        if not !incremental then measure_overflow (fun()->check_overflow ~check ?profile ?intersects ?on_bound_exceeded model states);
        visit states in
      let rec loop old=
        let next=Array.fold_left(fun reached event->
            before reached;
            let successor=apply event reached in
            if !incremental then measure_overflow (fun()->check_successor event successor);
            measure_bfs profile (fun p->p.unions) (fun()->reached ||| successor))old model.image_events in
        if equals old next then old else begin round();before next;loop next end in
      round();
      check();
      measure_overflow (fun()->check_overflow ~check ?profile ?intersects ?on_bound_exceeded:report model model.initial);
      visit model.initial;
      loop model.initial
    | "chaining"->
      let rec loop old=round();tick old;
        let next=Array.fold_left(fun reached event->
          tick reached;
          let successor=apply event reached in
          measure_bfs profile (fun p->p.unions) (fun()->reached ||| successor))old model.image_events in
        if equals old next then old else loop next in loop model.initial
    | "delta-worklist"->
      let reached=ref model.initial and pending=Queue.create() in
      let enqueue states=
        (* Merging whole batches preserves fairness: every queued state is
           eventually presented to every event, including independent ones. *)
        if Queue.length pending>=model.config.batch_limit then begin
          let batches=ref[states] in
          Queue.iter(fun batch->batches:=batch::!batches)pending;Queue.clear pending;
          Queue.push(any !batches)pending;model.metrics.merges<-model.metrics.merges+1
        end else Queue.push states pending;
        model.metrics.queue_peak<-max model.metrics.queue_peak(Queue.length pending) in
      enqueue model.initial;
      while not(Queue.is_empty pending) do
        round();let delta=Queue.pop pending in tick delta;
        Array.iter(fun event->check();let fresh=apply event delta &&& not' !reached in
          if not(equals fresh f) then begin reached:= !reached ||| fresh;enqueue fresh end)model.image_events
      done; !reached
    | _->
      let reached=ref model.initial and frontier=ref model.initial in
      (* An image of a checked frontier can only introduce an overflow
         predicate through variables that its firing writes. Dense rounds
         go back to one full check on the next frontier. Native shortcuts
         can add images outside this callback, so keep their full checks. *)
      let incremental=ref(model.filter_frontier && Option.is_none and_exists_bounded &&
        Option.is_some model.reduction && Option.is_none model.relation_partitions) in
      let frontier_checked=ref false in
      let report=Option.map(fun callback witness->callback witness;incremental:=false)on_bound_exceeded in
      let check_successor=if !incremental then overflow_after_image ~check ?profile ?intersects ?on_bound_exceeded:report model
        else fun ?shortcut:_ _ _->() in
      let incremental_budget=Array.fold_left(fun n event->
        if equals f event.overflow then n else n+1)0 model.explore_events / 2 in
      let group_guards=if model.filter_frontier then
        Some(Array.map(fun group->
          defer(fun ()->check(); any (Array.to_list(Array.map(fun event->event.guard)group))))
          model.event_groups)
        else None in
      let shortcuts=defer(fun ()->match and_exists_bounded with
          | None -> []
          | Some and_exists_bounded -> make_loop_shortcuts ~check ~and_exists_bounded
              ~shortcut_budget ~variable_limit:shortcut_variable_limit model) in
      let jump states =
        let pending=List.filter (fun (_,_,used) -> not !used) (Deferred.force shortcuts) in
        let small_frontier () =
          try count_nodes states<=shortcut_node_limit with Out_of_memory -> false in
        if pending=[] || not (small_frontier ()) then [] else
        (* Try largest powers first. Queue the final endpoint of each chain
           for ordinary exploration. Earlier endpoints can prove witnesses. *)
        List.filter_map (fun (image,powers,used) ->
            let current=ref states in
            List.iter (fun power ->
                model.metrics.shortcut_images<-model.metrics.shortcut_images+1;
                let result=try image !current power with Out_of_memory -> None in
                match result with
                | Some next when not (equals next f || equals next !current) ->
                  current:=next;
                  used:=true;
                  on_states next
                | _ -> ()) powers;
            if !used then Some !current else None) pending in
      let add_shortcuts successors states =
        match and_exists_bounded with
        | None -> successors
        | Some bounded ->
          List.fold_left (fun successors endpoint ->
              check ();
              try
                match shortcut_budget(fun()->bounded ~work:shortcut_work_limit VarsSet.empty
                        (not' successors) (not' endpoint)) with
                | Some complement -> not' complement
                | None -> successors
              with Out_of_memory -> successors) successors (jump states) in
      while not(equals !frontier f) do
        round();check();
        if not !frontier_checked then
          measure_overflow(fun()->check_overflow ~check ?profile ?intersects ?on_bound_exceeded:report model !frontier);
        visit !frontier;
        Option.iter(fun sample->measure_bfs profile (fun p->p.frontier_probe)
          (fun()->sample !reached !frontier))on_frontier;
        let source=if model.config.strategy="bfs-reached" then !reached else !frontier in
        let all_images_checked=ref !incremental and checked_before=model.metrics.overflow_predicates in
        let on_image event states=
          if !all_images_checked then begin
            measure_overflow(fun()->check_successor event states);
            if not !incremental || model.metrics.overflow_predicates-checked_before>incremental_budget then
              all_images_checked:=false
          end in
        let successors=match model.reduction with
          | None->post ?profile ?group_guards ~check model source
          | Some _->post_valid ?profile ?group_guards ~check ~on_image model source in
        frontier_checked:= !all_images_checked;
        let successors=
          if model.metrics.rounds<=4 || model.metrics.rounds mod 32=0 then
            add_shortcuts successors !frontier
          else successors in
        let next=measure_bfs profile (fun p->p.frontier_filter) (fun()->successors &&& not' !reached) in
        reached:=measure_bfs profile (fun p->p.unions) (fun()-> !reached ||| next);
        frontier:=next
      done; !reached
end
