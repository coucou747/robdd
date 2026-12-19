open Symbolic_layout

module Make (B : Robdds.Intf.S with type var = int) = struct
  open B
  open Symbolic_model.Make(B)
  open Symbolic_image.Make(B)
  let chunks size events =
    let rec loop offset acc=if offset>=Array.length events then Array.of_list(List.rev acc) else
      let count=min size(Array.length events-offset) in loop(offset+count)(Array.sub events offset count::acc) in loop 0 []
  let overlap_groups ~check ~variables ~limit events =
    let count=Array.length events in
    let readers=Array.make variables [] and writers=Array.make variables [] in
    let read_only=Array.mapi(fun i event->
      let reads=List.filter(fun v->not(List.mem v event.write_set))event.read_support in
      List.iter(fun v->readers.(v)<-i::readers.(v))reads;
      List.iter(fun v->writers.(v)<-i::writers.(v))event.write_set;
      reads)events in
    let used=Array.make count false and score=Array.make count 0 in
    let group seed =
      let candidates=ref [] in
      let add_score weight i=
        if not used.(i) then begin
          if score.(i)=0 then candidates:=i::!candidates;
          score.(i)<-score.(i)+weight
        end in
      let rec grow remaining members i=
        check();
        used.(i)<-true;
        let event=events.(i) in
        let members=event::members in
        if remaining=1 then members else begin
          (* Score each shared write/write bit twice and each write/read bit once.
             The configured event order breaks ties. *)
          List.iter(fun v->
            List.iter(add_score 1)readers.(v);
            List.iter(add_score 2)writers.(v))event.write_set;
          List.iter(fun v->List.iter(add_score 1)writers.(v))read_only.(i);
          let best=List.fold_left(fun best k->
            if used.(k) then best
            else if best<0 || score.(k)>score.(best) || (score.(k)=score.(best) && k<best) then k
            else best)(-1)!candidates in
          if best<0 then members else grow (remaining-1) members best
        end in
      let members=grow limit [] seed in
      List.iter(fun i->score.(i)<-0)!candidates;
      Array.of_list(List.rev members) in
    let groups=ref [] in
    Array.iteri(fun i _->if not used.(i) then groups:=group i::!groups)events;
    Array.of_list(List.rev !groups)
  type transition_family={members:int array;place_groups:int array array;options:int array array;contract:Transform_contract.t}
  let transition_families ~check model events =
    let transition_by_id=Hashtbl.create(Array.length model.net.transitions) in
    let transition_index=Hashtbl.create(Array.length model.net.transitions) in
    Array.iteri(fun i (tr:Petri.transition)->Hashtbl.replace transition_by_id tr.id tr;Hashtbl.replace transition_index tr.id i)model.net.transitions;
    let arc_key arcs=List.sort compare arcs |> List.map(fun(i,n)->string_of_int i^":"^Z.to_string n)
      |> String.concat ";" in
    let by_post=Hashtbl.create 32 and post_order=ref [] in
    Array.iteri(fun event_index event->
      check();
      match Hashtbl.find_opt transition_by_id event.id with
      | None->()
      | Some tr->
        let key=arc_key tr.post in
        if not(Hashtbl.mem by_post key) then post_order:=key::!post_order;
        Hashtbl.replace by_post key (event_index::Option.value ~default:[](Hashtbl.find_opt by_post key))
    )events;
    let families=ref [] in
    List.iter(fun post->
      let members=Array.of_list(Hashtbl.find by_post post) in
      (* Small groups do not amortize the cost of detecting a product. *)
      if Array.length members>=16 then begin
        let transitions=Array.map(fun i->Hashtbl.find transition_by_id events.(i).id)members in
        let places=Array.to_list(Array.map(fun (tr:Petri.transition)->List.map fst tr.pre)transitions)
          |> List.concat |> List.sort_uniq Int.compare |> Array.of_list in
        let place_index=Hashtbl.create(Array.length places) in
        Array.iteri(fun i place->Hashtbl.add place_index place i)places;
        let rows=Array.map(fun (tr:Petri.transition)->
          let values=Array.make(Array.length places)Z.zero in
          List.iter(fun(p,n)->values.(Hashtbl.find place_index p)<-n)tr.pre;
          values)transitions in
        let signature row=Array.to_list row |> List.map Z.to_string |> String.concat "," in
        let representatives=Hashtbl.create(Array.length rows) and unique_rows=ref [] in
        Array.iteri(fun i row->let key=signature row in
          if not(Hashtbl.mem representatives key) then begin
            Hashtbl.add representatives key i;
            unique_rows:=(i,row)::!unique_rows
          end)rows;
        let unique_rows=Array.of_list(List.rev !unique_rows) in
        let dimensions=Array.length places and row_count=Array.length unique_rows in
        if row_count>=16 then begin
          let domains=Array.init dimensions(fun col->
            let values=Hashtbl.create 4 in
            Array.iter(fun (_,row)->Hashtbl.replace values (Z.to_string row.(col)) ())unique_rows;
            Hashtbl.length values) in
          let parent=Array.init dimensions Fun.id in
          let rec root i=if parent.(i)=i then i else begin parent.(i)<-root parent.(i);parent.(i) end in
          let union i j=let a=root i and b=root j in if a<>b then parent.(b)<-a in
          let variable=Array.to_list(Array.init dimensions Fun.id)
            |> List.filter(fun i->domains.(i)>1) |> Array.of_list in
          Array.iteri(fun vi i->
            for vj=vi+1 to Array.length variable-1 do
              check();
              let j=variable.(vj) and pairs=Hashtbl.create 16 in
              Array.iter(fun (_,row)->Hashtbl.replace pairs (Z.to_string row.(i)^"/"^Z.to_string row.(j)) ())unique_rows;
              if Hashtbl.length pairs < domains.(i)*domains.(j) then union i j
            done
          )variable;
          let components=Hashtbl.create 16 in
          Array.iter(fun i->let r=root i in
            Hashtbl.replace components r (i::Option.value ~default:[](Hashtbl.find_opt components r)))variable;
          let groups=Hashtbl.fold(fun _ xs acc->Array.of_list(List.sort Int.compare xs)::acc)components []
            |> List.sort(fun a b->Int.compare a.(0) b.(0)) |> Array.of_list in
          let option_indices=Array.map(fun group->
            let seen=Hashtbl.create 8 and options=ref [] in
            Array.iter(fun (row_index,row)->
              let key=Array.to_list group |> List.map(fun i->Z.to_string row.(i)) |> String.concat "," in
              if not(Hashtbl.mem seen key) then begin
                Hashtbl.add seen key ();
                options:=row_index::!options
              end)unique_rows;
            Array.of_list(List.rev !options))groups in
          let product=ref 1 in
          Array.iter(fun options->
            if Array.length options=0 || !product>row_count/Array.length options then product:=row_count+1
            else product:= !product*Array.length options)option_indices;
          (* Pairwise dependencies propose the factors; exact cardinality
             certifies that their product is the complete observed family. *)
          if Array.length groups>=2 && !product=row_count then begin
            let option_events=Array.map(fun choices->Array.map(fun row_index->members.(fst unique_rows.(row_index)))choices)option_indices in
            let members=Array.to_list members |> List.sort_uniq Int.compare |> Array.of_list in
            let transition_ids=Array.to_list members |> List.map(fun i->events.(i).id) in
            let contract=Transform_contract.make ~name:"cartesian-transition-family"
              ~guarantee:Transform_contract.Exact_transition_relation ~provenance:transition_ids
              ~before:["transitions",Array.length members]
              ~after:["factors",Array.length groups] () in
            families:={members;place_groups=Array.map(fun group->Array.map(fun i->places.(i))group)groups;
              options=option_events;contract}::!families
          end
        end
      end
    )(List.rev !post_order);
    List.rev !families

  let build_relation_partitions ~check model events =
    let target=Array.fold_left(fun map field->
      List.fold_left(fun map (v,w)->VarsMap.add v w map)map(field_pairs field))
      VarsMap.empty model.fields in
    let pairs vars=List.map(fun v->v,VarsMap.find v target)(VarsSet.elements vars) in
    let identity vars=all(List.map(fun (v,w)->equal_var v w)(pairs vars)) in
    let place_mask places=Array.fold_left(fun mask place->
      let source=model.place_support.(place) in
      let target=List.map(fun v->Option.value ~default:v (VarsMap.find_opt v target))source in
      VarsSet.union mask (VarsSet.from_list(source @ target)))
      VarsSet.empty places in
    let transition_by_id=Hashtbl.create(Array.length model.net.transitions) in
    let transition_index=Hashtbl.create(Array.length model.net.transitions) in
    Array.iteri(fun i (tr:Petri.transition)->Hashtbl.replace transition_by_id tr.id tr;
      Hashtbl.replace transition_index tr.id i)model.net.transitions;
    let support_with_targets source =
      let source=VarsSet.from_list source in
      VarsSet.union source (VarsSet.from_list(List.filter_map(fun v->VarsMap.find_opt v target)(VarsSet.elements source))) in
    let budget=Planner_budget.create ~timeout:model.config.timeout in
    let cache_key expression=Digest.to_hex(Digest.string(Dependency.version (Option.get model.dependency)^":"^
      model.config.relation^":"^Yojson.Safe.to_string(Symbolic_plan.relation_to_json expression))) in
    let families=if model.config.relation="partitioned" then
      try
        let within_budget ()=check();Planner_budget.check budget in
        within_budget();
        let found=transition_families ~check:within_budget model events
          |> List.sort(fun left right->Int.compare(Array.length right.members)(Array.length left.members)) in
        within_budget();List.filteri(fun i _->i<32)found
      with Planner_budget.Exhausted->model.metrics.planning_budget_exhausted<-true;[]
    else [] in
    model.metrics.planning_budget_seconds<-Planner_budget.limit budget;
    let build_family family =
      check();
      let peer_array=events in
      let varying=Array.to_list family.place_groups |> List.concat_map Array.to_list in
      let variable_set=List.sort_uniq Int.compare varying in
      let all_places=Array.to_list family.members |> List.concat_map(fun i->
        let tr=Hashtbl.find transition_by_id peer_array.(i).id in
        List.map fst tr.pre @ List.map fst tr.post) |> List.sort_uniq Int.compare in
      let common=List.filter(fun place->not(List.mem place variable_set))all_places |> Array.of_list in
      let masks=Array.map place_mask family.place_groups in
      let choice_places=Array.to_list family.place_groups |> List.concat_map Array.to_list
        |> List.sort_uniq Int.compare |> Array.of_list in
      let choice_masks=Array.map(fun place->place_mask [|place|])choice_places in
      let common_mask=place_mask common in
      let represented=Array.for_all(fun group->Array.for_all(fun place->
        model.place_support.(place)<>[])group)family.place_groups in
      let independent=ref represented in
      for i=0 to Array.length choice_masks-1 do
        let mask=choice_masks.(i) in
        if VarsSet.cardinal(VarsSet.union mask common_mask)<
           VarsSet.cardinal mask+VarsSet.cardinal common_mask then independent:=false;
        for j=0 to i-1 do
          let left=choice_masks.(i) and right=choice_masks.(j) in
          if VarsSet.cardinal(VarsSet.union left right)<VarsSet.cardinal left+VarsSet.cardinal right
          then independent:=false
        done
      done;
      let written=Array.fold_left(fun written i->
        List.fold_left(fun written v->VarsSet.add v written)written peer_array.(i).write_set)
        VarsSet.empty family.members in
      let independent= !independent && Array.for_all(fun i->match peer_array.(i).update with
        | Simple _->false | Local_relation _ | Mixed _->true)family.members in
      if not independent then None else begin
        let factors=Array.mapi(fun group options->
          let quantified=Array.fold_left(fun mask (i,vars)->
            if i=group then mask else VarsSet.union mask vars)
            VarsSet.empty (Array.mapi(fun i mask->i,mask)masks) in
          let support=VarsSet.union common_mask masks.(group) in
          let root=defer(fun ()->any(Array.to_list options |> List.map(fun event_index->
            check();
            let event=peer_array.(event_index) in
            let branch=Deferred.force event.relation &&& identity(VarsSet.diff written (VarsSet.from_list event.write_set)) in
            and_exists quantified t branch))) in
          root,support)family.options in
        model.metrics.factored_families<-model.metrics.factored_families+1;
        model.metrics.factored_transitions<-model.metrics.factored_transitions+Array.length family.members;
        model.metrics.factored_factors<-model.metrics.factored_factors+Array.length family.place_groups;
        model.metrics.transform_certificates<-family.contract::model.metrics.transform_certificates;
        let schedule=Symbolic_plan.order_factors
          ~quantify:(VarsSet.elements written) (Array.map(fun (_,support)->
            {Symbolic_plan.label="family";support=VarsSet.elements support})factors) in
        let expression=Symbolic_plan.Product(Array.to_list(Array.map(fun options->
          Symbolic_plan.Union(Array.to_list(Array.map(fun event_index->Symbolic_plan.Event(peer_array.(event_index).id))options)))family.options)) in
        Some({movement=paired_transfer(pairs written);factors;written;
          relation=defer(fun ()->all(Array.to_list(Array.map(fun(root,_)->Deferred.force root)factors)));schedule;
          expression;state_plan=Symbolic_plan.Apply(expression,Symbolic_plan.Initial);cache_key=cache_key expression},schedule)
      end in
    let timing_start=Unix.gettimeofday() in
    let factored,used=if model.config.relation="partitioned" then begin
      let used=Array.make(Array.length events)false and plans=ref [] in
      List.iter(fun family->match build_family family with
        | None->()
        | Some(plan,schedule)->
          Array.iter(fun i->used.(i)<-true)family.members;
          plans:=(plan,schedule)::!plans)families;
      List.rev !plans,used
    end else [],Array.make(Array.length events)false in
    let make_union_partition peers =
      let peers=Array.of_list peers in
      let written=Array.fold_left(fun written (event:event)->
        List.fold_left(fun written v->VarsSet.add v written)written event.write_set)VarsSet.empty peers in
      let root=defer(fun ()->any(Array.to_list peers |> List.map(fun (event:event)->
        check();Deferred.force event.relation &&& identity(VarsSet.diff written (VarsSet.from_list event.write_set))))) in
      let support=Array.fold_left(fun support (event:event)->
        VarsSet.union support (VarsSet.from_list event.read_support))written peers
        |> fun support->VarsSet.union support (support_with_targets (VarsSet.elements written)) in
      let factors=[|root,support|] in
      let schedule=Symbolic_plan.order_factors ~quantify:(VarsSet.elements written)
        [|{Symbolic_plan.label="transition-union";support=VarsSet.elements support}|] in
      let expression=Symbolic_plan.Union(Array.to_list(Array.map(fun event->Symbolic_plan.Event event.id)peers)) in
      {movement=paired_transfer(pairs written);factors;written;relation=root;schedule;
        expression;state_plan=Symbolic_plan.Apply(expression,Symbolic_plan.Initial);cache_key=cache_key expression} in
    let residual=Array.to_list(Array.mapi(fun i event->if used.(i) then None else Some event)events)
      |> List.filter_map Fun.id in
    let partitions=if model.config.relation="partitioned" then begin
      let available=max 1 (64-List.length factored) in
      let chunk_size=max 1 ((List.length residual+available-1)/available) in
      let dependency_support event=match model.dependency with
        | None->List.sort_uniq Int.compare(event.read_support@event.write_set)
        | Some dependencies->(Dependency.transition dependencies (Hashtbl.find transition_index event.id)).support in
      let ordered=List.sort(fun a b->
        let sa=List.length(dependency_support a) and sb=List.length(dependency_support b) in
        let c=Int.compare sb sa in if c=0 then String.compare a.id b.id else c)residual in
      let groups=Array.make available [] and supports=Array.make available VarsSet.empty
        and sizes=Array.make available 0 in
      List.iter(fun event->
        check();
        let candidates=List.init available Fun.id |> List.filter(fun i->sizes.(i)<chunk_size) in
        let best=List.fold_left(fun best i->match best with
          | None->Some i
          | Some previous->
            let support=VarsSet.from_list(dependency_support event) in
            let score i=VarsSet.cardinal(VarsSet.diff support supports.(i)),sizes.(i),i in
            if score i<score previous then Some i else best)None candidates |> Option.get in
        let support=VarsSet.from_list(dependency_support event) in
        groups.(best)<-event::groups.(best);supports.(best)<-VarsSet.union supports.(best)support; sizes.(best)<-sizes.(best)+1
      )ordered;
      let residual_plans=Array.to_list(Array.mapi(fun i peers->i,peers)groups)
        |> List.filter_map(fun(_,peers)->if peers=[] then None else Some(make_union_partition(List.rev peers))) in
      (List.map fst factored)@residual_plans
    end else begin
      let by_write=Hashtbl.create 16 and keys=ref [] in
      Array.iter(fun event->
        let key=event.write_set in
        if not(Hashtbl.mem by_write key)then keys:=key::!keys;
        Hashtbl.replace by_write key(event::Option.value ~default:[](Hashtbl.find_opt by_write key)))events;
      let blocks=List.rev !keys |> List.map(fun key->
        let peers=Hashtbl.find by_write key in
        let written=VarsSet.from_list key in
        make_union_partition peers,written,peers) in
      let blocks=if Config.greedy_groups model.config then begin
        let limit=List.length model.vars/model.config.relation_group_divisor in
        (* The cap limits fusion size, not transition coverage: a block which
           is too wide falls back to one exact partition per original event. *)
        List.concat_map(fun(plan,_,peers)->
          let support=Array.fold_left(fun s (_,vars)->VarsSet.union s vars)VarsSet.empty plan.factors in
          if VarsSet.cardinal support<=limit then [plan,plan.written]
          else List.map(fun event->make_union_partition [event],VarsSet.from_list event.write_set)peers)blocks
      end else List.map(fun(plan,written,_)->plan,written)blocks in
      let common=if model.config.relation="groups-fixed-mask" then
        Some (List.fold_left(fun bits((plan:relation_partition),_)->VarsSet.union bits plan.written)VarsSet.empty blocks)
        else None in
      List.map(fun((plan:relation_partition),_)->match common with
        | None->plan
        | Some written->
          let missing=VarsSet.diff written plan.written in
          let identity_factor=defer(fun ()->identity missing) in
          let factors=Array.append plan.factors [|identity_factor,support_with_targets(VarsSet.elements missing)|] in
          let schedule=Symbolic_plan.order_factors ~quantify:(VarsSet.elements written)
            (Array.mapi(fun i (_,support)->{Symbolic_plan.label="fixed-mask-"^string_of_int i;
              support=VarsSet.elements support})factors) in
          let expression=Symbolic_plan.Product[plan.expression;Symbolic_plan.Identity] in
          {movement=paired_transfer(pairs written);factors;
            written;relation=defer(fun ()->all(Array.to_list(Array.map(fun(root,_)->Deferred.force root)factors)));schedule;
            expression;state_plan=Symbolic_plan.Apply(expression,Symbolic_plan.Initial);cache_key=cache_key expression})blocks
    end in
    model.metrics.planning_seconds<-Unix.gettimeofday()-.timing_start;
    partitions

  (* Projection over the written bits distributes over a union of enabling
     conditions. Only the forward images use these events. Named transitions,
     reverse images and overflow witnesses keep their original events. *)
  let fuse_assignments ~check ~within_components events =
    let buckets=Hashtbl.create 128 in
    Array.iteri(fun index event->
      check();
      Option.iter(fun key->
        match Hashtbl.find_opt buckets key with
        | None->Hashtbl.add buckets key (index,[event])
        | Some(first,peers)->Hashtbl.replace buckets key (first,event::peers)
      )(if within_components && event.write_set=[] then None else event.assignment_key)
    )events;
    Array.to_list (Array.mapi(fun index event->
      match event.assignment_key with
      | Some key when not within_components || event.write_set<>[]->
        let first,peers=Hashtbl.find buckets key in
        if index<>first then None else begin
          match peers with
          | [_]->Some event
          | _->
            check();
            let condition=List.rev_map(fun peer->match peer.update with
              | Simple assignment->assignment.condition
              | Mixed _->peer.guard &&& not' peer.overflow
              | Local_relation _->assert false)peers |> any in
            let read_support=List.concat_map(fun peer->peer.read_support)peers |> List.sort_uniq Int.compare in
            let level=List.fold_left(fun level peer->max level peer.level)event.level peers in
            let update=match event.update with
              | Simple update->Simple{update with condition}
              | Mixed _ as update->update
              | Local_relation _->assert false in
            let provenance=List.concat_map(fun peer->peer.provenance)peers in
            Some{event with update;guard=condition;overflow=f;read_support;level;provenance}
        end
      | _->Some event
    )events) |> List.filter_map Fun.id |> Array.of_list

  (* For different fixed outputs with one write mask, preserve the
     guard-to-output association and eliminate the old bits once. The shared
     scratch bits never occur in reached sets or in the original events. *)
  let union_same_write ~check ~first_scratch ~width events =
    let first=Hashtbl.create 32 and groups=Hashtbl.create 32 in
    let unions=ref 0 in
    Array.iteri(fun i event->
      check();
      match event.update with
      | Simple update when update.overwritten<>[] && List.length update.overwritten<=width->
        let written=update.overwritten in
        if not(Hashtbl.mem first written) then Hashtbl.add first written i;
        let previous=Option.value ~default:[](Hashtbl.find_opt groups written) in
        Hashtbl.replace groups written (event::previous)
      | _->())events;
    let union written peers =
      if Array.length peers=1 then peers.(0) else begin
        incr unions;
        let representative=peers.(0) in
        let written_bits=VarsSet.from_list written in
        let source_map=ref [] and target_map=ref [] and pairs=ref [] in
        let offset=ref 0 in
        for v=0 to first_scratch-1 do
          let source=v+ !offset in
          let target=if VarsSet.mem v written_bits then begin
            incr offset;
            pairs:=(source,source+1)::!pairs;
            source+1
          end else source in
          if source<>v then source_map:=(v,source)::!source_map;
          if target<>v then target_map:=(v,target)::!target_map
        done;
        (* Table renaming preserves the order of the surviving variables.
           Place each temporary beside its old bit in this local frame. *)
        let movement=transfer ~source_map:!source_map ~target_map:!target_map !pairs in
        let relation=defer(fun()->any(Array.to_list(Array.map(fun event->
          check();
          match event.update with
          | Simple update->
            remap movement.enter_source update.condition &&& remap movement.enter_target update.assigned
          | Mixed _ | Local_relation _->assert false)peers))) in
        let read_support=Array.to_list peers |> List.concat_map(fun e->e.read_support)
          |> List.sort_uniq Int.compare in
        let level=Array.fold_left(fun n e->max n e.level)representative.level peers in
        let provenance=Array.to_list peers |> List.concat_map(fun peer->peer.provenance) in
        {representative with update=Local_relation movement;assignment_key=None;same_write_union=true;provenance;
          guard=t;overflow=f;relation;read_support;level}
      end in
    let events=Array.to_list(Array.mapi(fun i event->
      match event.update with
      | Simple update->
        let written=update.overwritten in
        (match Hashtbl.find_opt first written with
         | None->[event]
         | Some index when index=i->
           let peers=Hashtbl.find groups written |> List.rev |> Array.of_list in
           chunks 32 peers |> Array.map(union written) |> Array.to_list
         | Some _->[])
      | Mixed _ | Local_relation _->[event])events) |> List.concat |> Array.of_list in
    events,!unions

  let configure_events ?(check=(fun()->())) ~union_width ~stable_indices model =
    let unique=List.sort_uniq Int.compare in
    let events=Array.mapi(fun ti e->
      if e.read_support<>[] || e.write_set<>[] then e else begin
        let tr=model.net.transitions.(ti) in
        let read_support=List.concat_map(fun i->Array.to_list model.fields.(i).current)(Petri.Arcs.touched tr) |> unique in
        let write_set=List.concat_map(fun i->Array.to_list model.fields.(i).current)e.affected |> unique in
        {e with read_support;write_set}
      end)model.events |> Array.map(fun e->{e with level=List.fold_left max 0(e.read_support@e.write_set)}) in
    let support e=unique(e.read_support@e.write_set) in
    let compare_support a b=let c=Int.compare(List.length(support a))(List.length(support b)) in if c=0 then String.compare a.id b.id else c in
    (match model.config.event_order with
      | "reverse"->let copy=Array.copy events in Array.iteri(fun i _->events.(i)<-copy.(Array.length events-i-1))events
      | "top"->Array.stable_sort(fun a b->Int.compare a.level b.level)events
      | "support"->Array.stable_sort compare_support events
      | _->());
    let explore_events=match model.reduction with
      | None->events
      | Some reduction->
        let index=Hashtbl.create(Array.length model.net.transitions) in
        Array.iteri(fun i (tr:Petri.transition)->Hashtbl.add index tr.id i)model.net.transitions;
        Array.of_list(Array.to_list events |> List.filter(fun e->
          let i=Hashtbl.find index e.id in
          (Reduction.transition_representative reduction).(i)=i && not (Reduction.disabled_transitions reduction).(i))) in
    let within_components=model.config.event_groups="component" in
    let assignments=fuse_assignments ~check ~within_components explore_events in
    let preimage_events,effect_fusion_stats=if model.config.effect_fusion && Config.local_relation model.config then
      fuse_preimage_effects ~check model.net assignments
    else assignments,{before=Array.length assignments;after=Array.length assignments;families=0;fused_transitions=0} in
    let image_events,unions=if union_width=0 then assignments,0 else
      union_same_write ~check ~first_scratch:(model.required_variables-union_width)
        ~width:union_width assignments in
    model.metrics.same_write_unions<-unions;
    model.metrics.same_write_merged<-Array.length assignments-Array.length image_events;
    let event_groups=if model.config.event_groups="size" then chunks model.config.group image_events
      else if model.config.event_groups="overlap" then
        overlap_groups ~check ~variables:model.required_variables ~limit:model.config.group image_events
      else begin
      let labels=if within_components then
        Event_components.labels ~check ~vertices:model.required_variables (Array.map support image_events)
        else [||] in
      let units=if model.config.event_groups="nupn" then Some(Nupn.groups model.net) else None in
      let buckets=Hashtbl.create 16 and keys=ref [] in
      let active_rank=if not stable_indices then None else begin
        let ranks=Array.make model.required_variables 0 in
        List.iteri(fun rank variable->ranks.(variable)<-rank)model.vars;
        Some ranks
      end in
      Array.iteri(fun i e->
        let bits=support e in
        let key=match units with
          | Some units->List.mapi(fun k places->k,Array.exists(fun i->List.exists(fun v->List.mem v bits)(Array.to_list model.fields.(i).current))places)units |> List.filter_map(fun(k,touches)->if touches then Some(string_of_int k) else None) |> String.concat ","
          | None when within_components->string_of_int labels.(i)
          | None->
            let level=Option.fold ~none:e.level ~some:(fun ranks->ranks.(e.level))active_rank in
            string_of_int(level / model.config.group) in
        if not(Hashtbl.mem buckets key) then keys:=key::!keys;
        Hashtbl.replace buckets key (e::Option.value ~default:[](Hashtbl.find_opt buckets key)))image_events;
      List.rev !keys |> List.concat_map(fun key->chunks model.config.group(Array.of_list(List.rev(Hashtbl.find buckets key))) |> Array.to_list) |> Array.of_list
    end in
    (* The generic partitioned mode keeps one union relation for exploration;
       original events and guards remain available to property evaluation. *)
    let dependency=Dependency.make ~net:model.net ~place_support:model.place_support
      ~place_variables:(Array.map(fun field->Array.to_list field.current)model.fields) () in
    let planning_model={model with dependency=Some dependency;events} in
    let relation_partitions=if (Config.groups_relation model.config && not(Config.compact_same_write model.config))
      || model.config.relation="partitioned" then
      Some(build_relation_partitions ~check planning_model explore_events) else None in
    {model with events;explore_events;image_events;preimage_events;effect_fusion_stats;event_groups;relation_partitions;dependency=Some dependency}
end
