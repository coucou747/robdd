open Symbolic_layout

module Make (B : Robdds.Intf.S with type var = int) = struct
  open B
  open Symbolic_model.Make(B)
  let full_relation model (e:event)=Deferred.force e.relation &&& all(Array.to_list(Array.mapi(fun i fld->
    if List.mem i e.affected then t else all(List.map2 equal_var (Array.to_list fld.current) (Array.to_list fld.next)))model.fields))
  let full_image model relation states =
    let pairs=Array.to_list model.fields |> List.concat_map field_pairs in
    let _,leave_target=renamings pairs in
    and_exists_flip (VarsSet.from_list model.vars) leave_target states relation
  let full_preimage ~quantify model relation states =
    let pairs=Array.to_list model.fields |> List.concat_map(fun fld->List.combine (Array.to_list fld.current) (Array.to_list fld.next)) in
    quantify (VarsSet.from_list(List.map snd pairs)) relation (rename_variables (VarsMap.from_list pairs) states)
  let post_simple states update=update.assigned &&& and_exists(VarsSet.from_list update.overwritten)states update.condition
  let pre_simple states update=update.condition &&& and_exists(VarsSet.from_list update.overwritten)states update.assigned
  let remap map states=if VarsMap.is_empty map then states else rename_variables map states
  let post_relation movement relation states =
    if equals states f then f else
    let framed=remap movement.enter_source states in
    and_exists_flip movement.source movement.leave_target framed (Deferred.force relation)
  let post_mixed (update:mixed_update) relation states =
    if equals states f then f else
    let framed=remap update.movement.enter_source states in
    update.fixed_values &&& and_exists_flip update.project_source update.movement.leave_target
      framed (Deferred.force relation)
  let image_unfiltered ?(guarded=false) model event states =
    model.metrics.images<-model.metrics.images+1;
    let without_overflow ()=
      (if guarded then states else states &&& event.guard) &&& not' event.overflow in
    if equals states f then f else match event.update with
    | Simple update->
      (match model.and_exists_assign with
       | Some project->project (VarsSet.from_list update.overwritten) states update.condition update.assigned
       | None->post_simple states update)
    | _ when Option.is_some model.phase_image->(Option.get model.phase_image) event states
    | Mixed update->
      (* Guards read old values. Project every written source bit before
         installing the constant outputs in the stable frame. *)
      post_mixed update event.relation (without_overflow ())
    | Local_relation movement->
    if model.config.relation="partitioned" then full_image model (full_relation model event) states else
    let states=match model.reduction with
      | None->states
      | Some _->without_overflow () in
    post_relation movement event.relation states
  let image ?guarded ?exclude model event states =
    match exclude,event.update,model.and_exists_assign_except with
    | Some known,Simple update,Some project->
      model.metrics.images<-model.metrics.images+1;
      project (VarsSet.from_list update.overwritten) states update.condition update.assigned known
    | _->
      let result=image_unfiltered ?guarded model event states in
      match exclude with None->result | Some known->result &&& not' known

  let preimage_with ~quantify ~quantify_flip ?source model event states =
    model.metrics.preimages<-model.metrics.preimages+1;
    if equals states f then f else match source,event.update with
    | _,Mixed update->
      let guard=event.guard &&& not' event.overflow in
      let guard=match source with Some s->s &&& guard | None->guard in
      if equals guard f then f else
      (* The target must match the constants before their bits are removed. *)
      let target=quantify update.project_target states update.fixed_values in
      let target=remap update.movement.enter_target target in
      let filtered=target &&& remap update.movement.enter_source guard in
      if equals filtered f then f else
      quantify_flip update.movement.target update.movement.leave_source (Deferred.force event.relation) filtered
    | Some source,Simple update->
      let condition=source &&& update.condition in
      if equals condition f then f else
      condition &&& quantify (VarsSet.from_list update.overwritten) states update.assigned
    | Some source,Local_relation movement when Config.local_relation model.config->
      let guard=source &&& event.guard &&& not' event.overflow in
      if equals guard f then f else
      let target=remap movement.enter_target states in
      let filtered=target &&& remap movement.enter_source guard in
      if equals filtered f then f else
      quantify_flip movement.target movement.leave_source (Deferred.force event.relation) filtered
    | _,Simple update->update.condition &&& quantify (VarsSet.from_list update.overwritten) states update.assigned
    | _,Local_relation movement->
    if model.config.relation="partitioned" then full_preimage ~quantify model (full_relation model event) states else
    let predecessors=quantify_flip movement.target movement.leave_source (Deferred.force event.relation)
      (remap movement.enter_target states) in
    match model.reduction with
    | None->predecessors
    | Some _->predecessors &&& event.guard &&& not' event.overflow
  let preimage ?source model event states =
    preimage_with ~quantify:and_exists ~quantify_flip:and_exists_flip ?source model event states

  (* Transitions with the same exact P/T delta have the same encoded
     assignment. For local relations, factor that assignment once and OR the
     valid enabling guards. Keep original events separately for fireability
     predicates and witness reconstruction. *)
  let fuse_preimage_effects ~check net events =
    let transition_by_id=Hashtbl.create(Array.length net.Petri.transitions) in
    Array.iter(fun (tr:Petri.transition)->Hashtbl.replace transition_by_id tr.id tr)net.transitions;
    let buckets=Hashtbl.create 128 and order=ref [] in
    Array.iteri(fun i (event:event)->
      check();
      match event.update with
      | Local_relation movement->
        let tr=Hashtbl.find transition_by_id event.id in
        let key=(List.sort compare tr.delta,List.sort_uniq Int.compare event.affected,movement) in
        (match Hashtbl.find_opt buckets key with
         | None->Hashtbl.add buckets key (i,[i,event]);order:=key::!order
         | Some(first,peers)->Hashtbl.replace buckets key (first,(i,event)::peers))
      | Simple _ | Mixed _->())events;
    let replacement=Hashtbl.create(Hashtbl.length buckets) in
    let removed=Array.make(Array.length events)false and families=ref 0 and transitions=ref 0 in
    List.iter(fun key->
      let first,peers=Hashtbl.find buckets key in
      match List.rev peers with
      | _::_::_ as peers->
        let representative=snd(List.hd peers) in
        let enabled=List.map(fun (_, (event:event))->event.guard &&& not' event.overflow)peers |> any in
        let read_support=List.concat_map(fun (_, (event:event))->event.read_support)peers
          |> List.sort_uniq Int.compare in
        let provenance=List.concat_map(fun (_,event)->event.provenance)peers in
        let combined={representative with guard=enabled;overflow=f;read_support;provenance} in
        Hashtbl.add replacement first combined;
        List.iter(fun (index,_)->if index<>first then removed.(index)<-true)peers;
        incr families;transitions:= !transitions+List.length peers
      | _->())(List.rev !order);
    let fused=Array.to_list(Array.mapi(fun i event->
      if removed.(i) then None else Some(Option.value ~default:event(Hashtbl.find_opt replacement i)))events)
      |> List.filter_map Fun.id |> Array.of_list in
    fused,{before=Array.length events;after=Array.length fused;families= !families;fused_transitions= !transitions}
  type bfs_timing={name:string;mutable calls:int;mutable seconds:float}
  type bfs_profile={and_exists:bfs_timing;unions:bfs_timing;overflow_checks:bfs_timing;
                    local_images:bfs_timing;global_images:bfs_timing;same_write_images:bfs_timing;
                    block_powers:bfs_timing;suffix_saturation:bfs_timing;
                    rename:bfs_timing;domain_filter:bfs_timing;frontier_filter:bfs_timing;
                    guards:bfs_timing;frontier_probe:bfs_timing;overflow_intersections:bfs_timing;
                    overflow_planning:bfs_timing;overflow_witness:bfs_timing;
                    mutable active_stack:(string * float) list;mutable active_predicate:string option;
                    mutable active_image:string option;
                    started:float;mutable next_sample:float;sample:(string * Yojson.Safe.t) list -> unit}
  let create_bfs_profile sample =
    let counter name={name;calls=0;seconds=0.} in
    let started=Unix.gettimeofday() in
    {and_exists=counter "and_exists";unions=counter "unions";overflow_checks=counter "overflow";
     local_images=counter "local_images";global_images=counter "global_images";
     same_write_images=counter "same_write_images";
     block_powers=counter "block_powers";
     suffix_saturation=counter "suffix_saturation";
     rename=counter "rename";domain_filter=counter "domain_filter";frontier_filter=counter "frontier_filter";
     guards=counter "guards";frontier_probe=counter "frontier_probe";
     overflow_intersections=counter "overflow_intersections";
     overflow_planning=counter "overflow_planning";overflow_witness=counter "overflow_witness";
     active_stack=[];active_predicate=None;active_image=None;
     started;next_sample=started;sample}
  let rename_calls profile = profile.rename.calls

  let sample_bfs_profile ?active profile now =
    let json c=c.name,`Assoc["calls",`Int c.calls;"seconds",`Float c.seconds] in
    profile.next_sample<-now+.5.;
    let active=match active,profile.active_stack with
      | Some name,_->`String name | None,(name,_)::_->`String name | _->`Null in
    let stack=List.map(fun (name,start)->`Assoc["operation",`String name;"seconds",`Float(now-.start)])
      profile.active_stack in
    let predicate=Option.fold ~none:`Null ~some:(fun name->`String name)profile.active_predicate in
    let image=Option.fold ~none:`Null ~some:(fun name->`String name)profile.active_image in
    profile.sample (("profiled_seconds",`Float(now-.profile.started))::("active_operation",active)::
      ("active_operations",`List stack)::("active_overflow_predicate",predicate)::("active_image_transition",image)::
      List.map json [profile.and_exists;profile.unions;profile.overflow_checks;
                     profile.rename;profile.domain_filter;profile.frontier_filter;
                     profile.local_images;profile.global_images;profile.same_write_images;profile.block_powers;
                     profile.suffix_saturation;profile.overflow_intersections;profile.overflow_planning;profile.overflow_witness;
                     profile.guards;profile.frontier_probe])
  let sample_bfs_profile_if_due profile =
    let now=Unix.gettimeofday() in
    if now>=profile.next_sample then sample_bfs_profile profile now

  let measure_bfs profile select f =
    match profile with None->f ()
    | Some profile->
      let counter=select profile in
      let start=Unix.gettimeofday() in
      let previous=profile.active_stack in
      profile.active_stack<-(counter.name,start)::previous;
      counter.calls<-counter.calls+1;
      Fun.protect ~finally:(fun()->
        counter.seconds<-counter.seconds+.(Unix.gettimeofday()-.start);
        profile.active_stack<-previous;
        sample_bfs_profile_if_due profile) (fun()->
        sample_bfs_profile_if_due profile;f ())
  let grouped ?(combine=any) group fn events =
    let rec loop acc batch n = function
      | []->combine(List.rev(if batch=[] then acc else combine batch::acc))
      | x::xs->let batch=fn x::batch in
        if n+1=group then loop(combine batch::acc) [] 0 xs else loop acc batch (n+1) xs in
    loop [] [] 0 events
  let observe model states=if model.config.diagnostics then begin
    let started=Unix.gettimeofday() in
    let nodes=count_nodes states in
    model.metrics.node_seconds<-model.metrics.node_seconds+.Unix.gettimeofday()-.started;
    model.metrics.peak_nodes<-max nodes model.metrics.peak_nodes
  end
  let planned_and_exists ?profile profile_select variables left right =
    measure_bfs profile profile_select (fun()->and_exists variables left right)
  let forward_partition ?(flip=true) ?profile states partition =
    let active=ref states in
    Array.iteri(fun step factor_index->
      let factor,_=partition.factors.(factor_index) in
      active:=planned_and_exists ?profile (fun p->p.and_exists)
        (VarsSet.from_list(Symbolic_plan.Int_set.elements partition.schedule.quantify_after.(step))) !active (Deferred.force factor)
    )partition.schedule.order;
    measure_bfs profile (fun p->p.and_exists) (fun()->
      let quantified=VarsSet.from_list(Symbolic_plan.Int_set.elements partition.schedule.final_quantify) in
      if flip then and_exists_flip quantified partition.movement.leave_target !active t
      else and_exists quantified !active t)
  let backward_partition ~check ~quantify states partition =
    let factors=Array.mapi(fun i (_,support)->{Symbolic_plan.label="pre-"^string_of_int i;
      support=VarsSet.elements support})partition.factors in
    let schedule=Symbolic_plan.order_factors ~quantify:(VarsSet.elements partition.movement.target) factors in
    let active=ref states in
    Array.iteri(fun step factor_index->
      check();
      let factor,_=partition.factors.(factor_index) in
      active:=quantify (VarsSet.from_list(Symbolic_plan.Int_set.elements schedule.quantify_after.(step))) !active (Deferred.force factor)
    )schedule.order;
    quantify (VarsSet.from_list(Symbolic_plan.Int_set.elements schedule.final_quantify)) !active t
  let post_valid ?exclude ?profile ?group_guards ?(check=ignore) ?(on_image=fun _ _->()) model states=
    let combine relations=check();measure_bfs profile (fun p->p.unions) (fun()->any relations) in
    let skip count=
      model.metrics.skipped_images<-model.metrics.skipped_images+count;
      f in
    let local_image event source guarded=
      check();
      let early_exclude=match event.update,model.and_exists_assign_except with
        | Simple _,Some _->exclude | _->None in
      let out=measure_bfs profile (fun p->p.local_images)
          (fun()->image ~guarded ?exclude:early_exclude model event source) in
      on_image event out;
      observe model out;out in
    let guard f=check();measure_bfs profile (fun p->p.guards) f in
    let local_group index group=
      match group_guards with
      | None->grouped ~combine model.config.group
          (fun event->local_image event states false) (Array.to_list group)
      | Some guards->
        (* A group is a disjunction, and each surviving event still sees the
           whole part of the frontier where it can fire. *)
        if equals f (guard (fun()->states &&& Deferred.force guards.(index))) then skip (Array.length group)
        else grouped ~combine model.config.group (fun event->
          let enabled=guard (fun()->states &&& event.guard) in
          if equals f enabled then skip 1 else local_image event enabled true)
          (Array.to_list group) in
    let result=match model.relation_partitions with
    | Some partitions->
      let shared_frame=model.config.relation="groups-fixed-mask" in
      let rename movement states=
        measure_bfs profile (fun p->p.rename) (fun()->remap movement.leave_target states) in
      let successors=grouped ~combine model.config.group (fun partition->
        model.metrics.images<-model.metrics.images+1;
        let out=forward_partition ~flip:(not shared_frame) ?profile states partition in
        observe model out;out) partitions in
      (* A common target frame makes renaming distribute over the union. *)
      (match partitions with
       | partition::_ when shared_frame->rename partition.movement successors
       | _->successors)
    | None when model.config.relation="global"->begin
      model.metrics.images<-model.metrics.images+1;
      measure_bfs profile (fun p->p.global_images) (fun()->full_image model (Deferred.force model.global) states)
    end
    | None->combine(Array.to_list(Array.mapi local_group model.event_groups)) in
    let result=match exclude with None->result | Some known->result &&& not' known in
    observe model result;result
  let post ?exclude ?profile ?group_guards ?check model states=
    let filter states=measure_bfs profile (fun p->p.domain_filter) (fun()->states &&& domain model) in
    filter(post_valid ?exclude ?profile ?group_guards ?check model (filter states))
  type preimage_progress = {
    mutable groups : (((unit -> unit) -> B.t) * (unit -> int)) list;
    mutable partial : B.t;
    finish : B.t -> B.t;
  }

  let preimage_retained_roots progress =
    1+List.fold_left(fun total (_,count)->total+count())0 progress.groups

  let start_preimage ?source ?events ?and_exists_bounded model states =
    let universe=domain model in
    let states=states &&& universe in
    let many variables root sources =
      match model.and_exists_many with
      | Some project when Array.length sources>1->project variables root sources
      | _->Array.map(and_exists variables root)sources in
    let quantify_for_group run =
      let work=ref 1_000_000 and depth=ref 5 and alternative=ref false in
      let completed=ref [] in
      let retained=if List.mem model.config.exam ["CTLCardinality";"CTLFireability"] then 8 else 32 in
      let lookup rename variables left right =
        List.find_map(fun(mapping,mask,a,b,value)->
          if VarsMap.equal Int.equal mapping rename && VarsSet.equal mask variables &&
             ((equals left a && equals right b)||(equals left b && equals right a))
          then Some value else None) !completed in
      let retain rename variables left right result =
        if List.length !completed<retained then completed:=(rename,variables,left,right,result)::!completed in
      let execute check =
        match and_exists_bounded with
        | None->run check and_exists and_exists_flip many
        | Some bounded->
          let quantify_mapped rename variables left right =
            let bounded ~work vars a b =
              if VarsMap.is_empty rename then bounded ~work vars a b else
              match model.and_exists_flip_bounded with
              | Some project->project ~work vars rename a b
              | None->Option.map (rename_variables rename) (bounded ~work vars a b) in
            let left,right=if !alternative then right,left else left,right in
            let rec split remaining piece bits =
              check();
              if equals piece f then f else
              match lookup rename variables left piece with
              | Some result->result
              | None->
                match bounded ~work:100_000 variables left piece with
                | Some result->
                  if remaining< !depth then retain rename variables left piece result;
                  result
                | None->
                (match remaining,bits with
                 | 0,_ | _,[] ->
                   (match bounded ~work:!work variables left piece with
                    | Some result->result
                    | None->
                      if !work<8_000_000 then work:= !work*2
                      else begin depth:=min 12 (!depth+2);alternative:=not !alternative end;
                      raise(Property_schedule.Slice Property_schedule.Work))
                 | depth,bit::rest->
                   let present=piece &&& asserttrue bit and absent=piece &&& assertfalse bit in
                   if equals present f then split depth absent rest
                   else if equals absent f then split depth present rest
                   else split (depth-1) present rest ||| split (depth-1) absent rest) in
            let bits=List.rev_append (VarsSet.elements variables) (List.rev model.vars) in
            split !depth right bits in
          let quantify_flip variables rename left right =
            quantify_mapped rename variables left right in
          let quantify_many variables root sources =
            let pending=Array.to_list sources |> List.filter(fun source->
              Option.is_none(lookup VarsMap.empty variables root source)) |> Array.of_list in
            (match model.and_exists_many_bounded with
             | Some project when Array.length pending>1 && List.length !completed<retained->
               check();
               let count=min (Array.length pending) (retained-List.length !completed) in
               let partial=project ~work:100_000 variables root (Array.sub pending 0 count) in
               Array.iteri(fun i result->retain VarsMap.empty variables root pending.(i) result)partial
             | _->());
            Array.map(quantify_mapped VarsMap.empty variables root)sources in
          run check (quantify_mapped VarsMap.empty) quantify_flip quantify_many in
      execute,(fun ()->3*List.length !completed) in
    let group_events events =
      let size=max 1 model.config.group and length=Array.length events in
      List.init ((length+size-1)/size)(fun group->quantify_for_group (fun check quantify quantify_flip quantify_many->
        let start=group*size in
        let group=List.init (min size (length-start))(fun offset->events.(start+offset)) in
        let projection (event:event) =match event.update with
          | Simple update->Some(VarsSet.from_list update.overwritten,update.assigned,update.condition)
          | Mixed update->Some(update.project_target,update.fixed_values,event.guard &&& not' event.overflow)
          | Local_relation _->None in
        let restrict guard=match source with None->guard | Some s->s &&& guard in
        let rec visit events =match events with
          | []->[]
          | (event:event)::rest->
            check();
            match model.and_exists_many with
            | None->preimage_with ~quantify ~quantify_flip ?source model event states :: visit rest
            | Some _->match projection event with
            | Some(vars,predicate,guard)->
              if equals (restrict guard) f then begin
                model.metrics.preimages<-model.metrics.preimages+1;visit rest
              end else begin
                let compatible,remaining=List.partition(fun event->match projection event with
                  | Some(mask,_,_)->VarsSet.equal vars mask | None->false)rest in
                let entries=List.filter_map(fun event->match projection event with
                  | Some(_,predicate,guard) when not(equals (restrict guard) f)->Some(event,predicate)
                  | _->model.metrics.preimages<-model.metrics.preimages+1;None)compatible in
                let entries=(event,predicate)::entries in
                let projections=quantify_many vars states (Array.of_list(List.map snd entries)) in
                let values=List.mapi(fun i (event,predicate)->
                  let prepared mask a b =
                    if VarsSet.equal mask vars && equals a states && equals b predicate
                    then projections.(i) else quantify mask a b in
                  preimage_with ~quantify:prepared ~quantify_flip ?source model event states)entries in
                values @ visit remaining
              end
            | _->preimage_with ~quantify ~quantify_flip ?source model event states :: visit rest in
        any(visit group))) in
    let groups=match events,model.relation_partitions with
    | Some events,_->group_events events
    | None,Some partitions->List.map(fun partition->quantify_for_group (fun check quantify _ _->
        check();
        model.metrics.preimages<-model.metrics.preimages+1;
        let target=remap partition.movement.enter_target states in
        backward_partition ~check ~quantify target partition))partitions
    | None,None when model.config.relation="global"->[quantify_for_group (fun check quantify _ _->
      check();
      model.metrics.preimages<-model.metrics.preimages+1;
      full_preimage ~quantify model (Deferred.force model.global) states)]
    | None,None->group_events model.preimage_events in
    let finish predecessors=
      let predecessors=universe &&& predecessors in
      match source with
      | Some guard when not(Config.local_relation model.config)->guard &&& predecessors
      | _->predecessors in
    {groups;partial=f;finish}

  let resume_preimage ~check progress =
    let rec run () =
      check();
      match progress.groups with
      | []->progress.finish progress.partial
      | (group,_)::rest->
        let partial=progress.partial ||| group check in
        progress.partial<-partial;
        progress.groups<-rest;
        run () in
    run ()

  let pre ?source ?and_exists_bounded ?(check=ignore) model states =
    resume_preimage ~check (start_preimage ?source ?and_exists_bounded model states)
  let deadlocks ?(check=(fun()->())) model reached=
    (* Intersect with the reached set before combining guards. Constructing the
       union over the whole encoded domain can dwarf the reachable graph. *)
    let remaining=ref reached and i=ref 0 in
    while !i<Array.length model.explore_events && not(equals !remaining f) do
      check(); remaining:= !remaining &&& not' model.explore_events.(!i).guard; incr i
    done;
    !remaining
  let decode model assignment=Array.mapi(fun i _->
    Array.fold_left(fun n (bit,predicate)->if fetch assignment predicate then Z.add n(Z.shift_left Z.one bit) else n)Z.zero
      (Array.mapi(fun bit predicate->bit,predicate)(token_bits model i)))model.fields
  let overflow_intersection ?profile ?intersects label states predicate =
    let compute ()=match intersects with
      | Some test when not(test states predicate)->f
      | _->states &&& predicate in
    match profile with
    | None->compute ()
    | Some p->
      let previous=p.active_predicate in
      p.active_predicate<-Some label;
      Fun.protect ~finally:(fun()->p.active_predicate<-previous) (fun()->
        measure_bfs profile (fun p->p.overflow_intersections) compute)

  let check_event_overflow ?profile ?intersects ?on_bound_exceeded model states event =
    if not(equals f event.overflow) then begin
      model.metrics.overflow_predicates<-model.metrics.overflow_predicates+1;
      let bad=overflow_intersection ?profile ?intersects event.id states event.overflow in
      if not(equals f bad) then measure_bfs profile (fun p->p.overflow_witness) (fun()->
        let exception Found of (int * bool) list in
        let assignment=try iter(fun bindings->raise(Found bindings))model.vars bad;None with Found bindings->Some bindings in
        let assignment=match assignment with Some a->a | None->Status.fail Internal_error "overflow predicate has no witness" in
        let marking=decode model(fun variable->List.assoc variable assignment) in
        let transition=Petri.transition model.net event.id in
        let successor=Petri.fire transition marking in
        let violations=Array.to_list(Array.mapi(fun place required->
          if Z.gt required model.bounds.(place) then Some Bound.{place;previous=model.bounds.(place);required;certified=model.certified.(place)} else None)successor)
          |> List.filter_map Fun.id in
        if violations=[] then Status.fail Internal_error "overflow witness does not exceed any place bound";
        match on_bound_exceeded with
        | Some callback->callback Bound.{transition=event.id;variables=Some model.required_variables;violations}
        | None->Status.fail Bound_exceeded "enabled firing leaves the encoded domain")
    end

  let check_overflow ?(check=ignore) ?profile ?intersects ?on_bound_exceeded model states =
    if not(equals f states) then
      Array.iter(fun event->
        if not(equals f event.overflow) then begin
          check();check_event_overflow ?profile ?intersects ?on_bound_exceeded model states event
        end)model.explore_events

  let overflow_after_image ~check ?profile ?intersects ?on_bound_exceeded model =
    let readers=Hashtbl.create 32 in
    Array.iteri(fun i event->
        check();
        if not(equals f event.overflow) then
          List.iter(fun variable->
              Hashtbl.replace readers variable
                ((i,event)::Option.value ~default:[] (Hashtbl.find_opt readers variable)))
            event.read_support)model.explore_events;
    let seen=Array.make (Array.length model.explore_events) 0 and stamp=ref 0 in
    let plans=Hashtbl.create 32 in
    let prepare ~shortcut event =
      incr stamp;
      let candidates=List.concat_map(fun variable->
        List.filter_map(fun (i,reader)->
          if seen.(i)= !stamp then None else begin
            seen.(i)<- !stamp;Some reader
          end)(Option.value ~default:[] (Hashtbl.find_opt readers variable)))event.write_set in
      let small bdd=count_nodes bdd<=256 in
      let classify=match event.update with
        | Simple update when not shortcut && small update.condition && small update.assigned->
          let written=VarsSet.from_list update.overwritten in
          fun reader->
            check();
            if not(small reader.overflow) then Some(reader,reader.overflow)
            else begin
              (* The assignment fixes the overwritten bits. On a successor,
                 the residual predicate is equivalent to the original one.
                 Its preimage must also be able to hold on a safe source. *)
              let residual=and_exists written update.assigned reader.overflow in
              if equals residual f ||
                 equals f (update.condition &&& residual &&& not' reader.overflow)
              then begin
                model.metrics.overflow_static_pruned<-model.metrics.overflow_static_pruned+1;
                None
              end else Some(reader,residual)
            end
        | _->fun reader->Some(reader,reader.overflow) in
      let candidates=List.filter_map classify candidates in
      (* Reuse small unions of residual guards. Only a positive result needs
         the original transition predicate to recover an overflow witness. *)
      let rec batch acc predicate members count = function
        | []->List.rev(if members=[] then acc else (predicate,members)::acc)
        | (reader,guard)::rest ->
          check();
          if members=[] then batch acc guard [reader] 1 rest
          else if count>=8 || not(small predicate && small guard) then
            batch ((predicate,members)::acc) guard [reader] 1 rest
          else
            let joined=predicate ||| guard in
            if small joined then batch acc joined (reader::members) (count+1) rest
            else batch ((predicate,members)::acc) guard [reader] 1 rest in
      batch [] f [] 0 candidates in
    fun ?(shortcut=false) event successor->
      if not(equals f successor) then begin
        let key=event.id,shortcut in
        let plan=match Hashtbl.find_opt plans key with
          | Some plan->plan
          | None->
            let plan=measure_bfs profile (fun p->p.overflow_planning) (fun()->prepare ~shortcut event) in
            Hashtbl.add plans key plan;plan in
        List.iter(fun (predicate,readers)->
          check();
          match readers with
          | [reader] when equals predicate reader.overflow->
            check_event_overflow ?profile ?intersects ?on_bound_exceeded model successor reader
          | _->
            model.metrics.overflow_predicates<-model.metrics.overflow_predicates+1;
            let label=String.concat "," (List.map(fun reader->reader.id)readers) in
            let bad=overflow_intersection ?profile ?intersects label successor predicate in
            if not(equals f bad) then
              List.iter(check_event_overflow ?profile ?intersects ?on_bound_exceeded model bad)readers)plan
      end
end
