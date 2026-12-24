open Symbolic_layout

module Make (B : Robdds.Intf.S with type var = int) = struct
  open B
  open Symbolic_model.Make(B)
  open Symbolic_arithmetic.Make(B)
  open Symbolic_compile.Make(B)
  open Symbolic_image.Make(B)
  open Symbolic_relations.Make(B)
  let compile_prepared ?(check=(fun()->())) ?(progress=(fun _->())) ?profile_events ?event_indices ?(constraints=[]) ?(probe_and=fun a b->Some(a &&& b))
      ?automatic ?and_exists_many_bounded ?and_exists_many ?and_exists_flip_bounded ?and_exists_assign ?and_exists_assign_except ?(defer_event_relations=false) ~backend plan net config =
    let automatic=Option.value ~default:config.Config.auto_strat automatic in
    let planned_variables=match plan with
      | Legacy layout->layout.legacy_required
      | Reduced(_,layout,_)->layout.required in
    Config.check_symbolic_variables planned_variables;
    let filter_frontier=config.Config.strategy="bfs-frontier" && Config.local_relation config
        && (config.exam="ReachabilityDeadlock" ||
            (backend=Config.Table && config.exam="StateSpace" && Array.length net.Petri.transitions>=128) ||
            Petri.is_unit_marked_graph ~check net) in
    let defer_relations=config.relation="partitioned" ||
      ((filter_frontier || (defer_event_relations && Config.local_relation config))
       && Option.is_none profile_events) in
    let model=match plan with
      | Legacy layout->compile_legacy ~backend layout net config
      | Reduced(reduction,layout,timings)->compile_reduced ~check ~progress ?profile_events ?event_indices
          (* Partitioned exploration builds only the representatives needed by
             certified transition-family factors, plus residual events. *)
          ~automatic ~constraints ~probe_and ~backend ~defer_relations
          reduction layout timings net config in
    progress "grouping";
    let start=Unix.gettimeofday() in
    let union_width,stable_indices=match plan with Legacy _->0,false
      | Reduced(_,layout,_)->layout.union_width,Option.is_some layout.reservation in
    let configured=configure_events ~check ~union_width ~stable_indices model in
    {configured with filter_frontier;and_exists_many_bounded;and_exists_many;and_exists_flip_bounded;and_exists_assign;and_exists_assign_except;
      preparation_timings=model.preparation_timings @ ["grouping",Unix.gettimeofday()-.start]}
  (* Internal edges of a certified phase preserve its fixed bit values.
     Local relations are cofactors of both their source and target frames;
     neither the relation nor the quantification and renaming maps need
     coordinates for these constants during a firing. *)
  let specialize_phase ~check ~fixed ~known
      ?(restrict_constants=fun bindings->
        let mask=VarsSet.from_list(List.map fst bindings) in
        let cube=all(List.map(fun(v,value)->assertvar v value)bindings) in
        fun root->and_exists mask root cube)
      ~restrict ~keep ~seed model =
    let variables=VarsSet.from_list(List.map fst fixed) in
    let cube=lazy(all(List.map(fun(v,value)->assertvar v value)fixed)) in
    let active v=not(VarsSet.mem v variables) in
    let local=Config.local_relation model.config in
    let moved map v=Option.value ~default:v (VarsMap.find_opt v map) in
    let active_frame leave v=active (moved leave v) in
    let specialize_movement movement =
      {source=VarsSet.filter (active_frame movement.leave_source) movement.source;
       target=VarsSet.filter (active_frame movement.leave_target) movement.target;
       enter_source=VarsMap.filter(fun v _->active v)movement.enter_source;
       leave_source=VarsMap.filter(fun _ v->active v)movement.leave_source;
       enter_target=VarsMap.filter(fun v _->active v)movement.enter_target;
       leave_target=VarsMap.filter(fun _ v->active v)movement.leave_target} in
    let specialize_relation movement relation =
      if fixed=[] then relation else defer(fun()->
        check();
        (* The two frames can share axes of unchanged fields. Require the
           same constant on a shared axis, even for an inconsistent input. *)
        let exception Conflicting_axes in
        let add bindings v value=match VarsMap.find_opt v bindings with
          | Some previous when previous<>value->raise Conflicting_axes
          | _->VarsMap.add v value bindings in
        try
          let bindings=List.fold_left(fun bindings (v,value)->
            let bindings=add bindings (moved movement.enter_source v) value in
            add bindings (moved movement.enter_target v) value)VarsMap.empty fixed in
          restrict_constants (VarsMap.bindings bindings) (Deferred.force relation)
        with Conflicting_axes->f) in
    let originals=Hashtbl.create 32 in
    let transitions=Hashtbl.create(Array.length model.net.transitions) in
    Array.iter(fun(tr:Petri.transition)->Hashtbl.add transitions tr.id tr)model.net.transitions;
    let events=Array.to_list model.explore_events |> List.filter_map(fun event->
      check();
      if not(keep event.id) then None else begin
        let tr=Hashtbl.find transitions event.id in
        let pre=List.filter(fun(p,_)->Option.is_none known.(p))tr.Petri.pre in
        let guard=if List.exists(fun(p,w)->Option.fold ~none:false ~some:(fun value->Z.lt value w)known.(p))tr.pre then f
          else all(List.map(fun(p,w)->not'(bits_le (Array.map restrict (token_bits model p)) (Z.pred w)))pre) in
        if equals guard f || equals event.guard f then None else
        let overflow=restrict event.overflow in
        let update,relation=match event.update with
          | Simple update->Simple {condition=guard &&& not' overflow;
              overwritten=List.filter active update.overwritten;assigned=restrict update.assigned},event.relation
          | Local_relation movement when local->
            Local_relation(specialize_movement movement),specialize_relation movement event.relation
          | Mixed update when local->
            let movement=update.movement in
            let project_source=VarsSet.filter (active_frame movement.leave_source) update.project_source in
            let project_target=VarsSet.diff update.project_target variables in
            let fixed_values=restrict update.fixed_values in
            Mixed{movement=specialize_movement movement;project_source;project_target;fixed_values},
              specialize_relation movement event.relation
          | other->other,event.relation in
        let write_set=List.filter active event.write_set in
        let read_support=List.concat_map(fun(p,_)->model.place_support.(p))pre @ write_set
          |>List.filter active |>List.sort_uniq Int.compare in
        let assignment_key=match update with Simple _->event.assignment_key|_->None in
        let specialized={event with guard;overflow;update;relation;assignment_key;read_support;write_set;
          level=List.fold_left max 0 (read_support@write_set)} in
        Hashtbl.add originals event.id (if local then specialized else event);
        Some specialized
      end) |> Array.of_list in
    let images=fuse_assignments ~check ~within_components:false events in
    (* Independence is established in the original marking coordinates.
       A place with no input arc in this phase is only an additive output.
       Independent firings that both add tokens to it still commute, and
       its exact accumulated value remains in the symbolic state. *)
    let passive=Array.make(Array.length model.net.places)true in
    Array.iter(fun event->
      let tr=Hashtbl.find transitions event.id in
      List.iter(fun(p,_)->passive.(p)<-false)tr.Petri.pre)events;
    let support event=
      List.concat_map(fun id->
        let tr=Hashtbl.find transitions id in
        Petri.Arcs.touched tr)event.provenance
      |> List.filter(fun p->Option.is_none known.(p) && not passive.(p))
      |> List.sort_uniq Int.compare in
    let labels=Event_components.labels ~check ~vertices:(Array.length model.net.places)
      (Array.map support images) in
    let components=Hashtbl.create 32 in
    Array.iteri(fun i event->let label=labels.(i) in
      Hashtbl.replace components label (event::Option.value ~default:[](Hashtbl.find_opt components label)))images;
    let groups=Hashtbl.to_seq components |>List.of_seq |>List.sort(fun(a,_)(b,_)->Int.compare a b)
      |>List.map(fun(_,events)->
        let events=Array.of_list events in
        Array.stable_sort(fun a b->Int.compare a.level b.level)events;
        chunks model.config.group events) in
    let offset=ref 0 in
    let ranges=List.map(fun groups->let first= !offset in offset:=first+Array.length groups;first,!offset)groups in
    let phase_image event states=
      let enabled=states &&& event.guard in
      let original=Hashtbl.find originals event.id in
      if local then begin
        (* Keep the pre-projection overflow predicate: an affine projection
           of the phase may have removed additional write-only axes. *)
        let filtered=enabled &&& not' original.overflow in
        match original.update with
        | Local_relation movement->post_relation movement original.relation filtered
        | Mixed update->post_mixed update original.relation filtered
        | Simple _->assert false
      end else restrict(image ~guarded:true model original (enabled &&& Lazy.force cube)) in
    let tokens=Some(Array.init(Array.length model.net.places)(fun place->
      defer(fun()->Array.map restrict (token_bits model place)))) in
    {model with phase_components=Some ranges;phase_image=Some phase_image;tokens;vars=List.filter active model.vars;
      config={model.config with strategy="block-delta"};metrics=metrics();
      initial=restrict seed;domain=defer(fun()->restrict(domain model));
      events;explore_events=events;image_events=images;preimage_events=images;
      event_groups=Array.concat groups;relation_partitions=None}

  (* A certified affine reconstruction makes the selected write-only
     coordinates redundant during the local closure. Relational images
     may use any encoded old value: their other outputs are independent
     of those coordinates, and the real firing is always representable. *)
  let project_phase ~drop model =
    let variables=VarsSet.from_list drop in
    let project root=remove_variables variables root in
    let active v=not(VarsSet.mem v variables) in
    let specialize event=
      let update=match event.update with
        | Simple update->Simple{condition=project update.condition;
          overwritten=List.filter active update.overwritten;assigned=project update.assigned}
        | other->other in
      let read_support=List.filter active event.read_support and write_set=List.filter active event.write_set in
      {event with update;guard=project event.guard;overflow=project event.overflow;
       read_support;write_set;level=List.fold_left max 0(read_support@write_set)} in
    let original=Option.get model.phase_image in
    {model with phase_image=Some(fun event states->project(original event states));
      vars=List.filter active model.vars;initial=project model.initial;
      domain=defer(fun()->project(domain model));metrics=metrics();
      events=Array.map specialize model.events;
      explore_events=Array.map specialize model.explore_events;
      image_events=Array.map specialize model.image_events;
      preimage_events=Array.map specialize model.preimage_events;
      event_groups=Array.map(Array.map specialize)model.event_groups}

  let compile ?check ?(progress=(fun _->())) ?profile_events ?floor_bounds net config =
    let plan=prepare ?check ~progress ?floor_bounds net config in
    compile_prepared ?check ~progress ?profile_events ~backend:Config.C68mt plan net config
end
