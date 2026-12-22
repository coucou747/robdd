open Symbolic_layout

module Make (B : Robdds.Intf.S with type var = int) = struct
  open B
  let defer=Deferred.create
  let all=function []->t | xs->conj xs
  let any=function []->f | xs->disj xs
  let eq a b=not' ((a &&& not' b) ||| (not' a &&& b))
  type field={current:int array; next:int array; slot:int option}
  type simple_update={condition:B.t;overwritten:int list;assigned:B.t}
  type transfer={source:VarsSet.t;target:VarsSet.t;
                 enter_source:int VarsMap.t;leave_source:int VarsMap.t;
                 enter_target:int VarsMap.t;leave_target:int VarsMap.t}
  type mixed_update={movement:transfer;project_source:VarsSet.t;project_target:VarsSet.t;fixed_values:B.t}
  type local_update=Simple of simple_update | Local_relation of transfer | Mixed of mixed_update
  let renamings pairs =
    let changed=List.filter(fun (before,after)->before<>after)pairs in
    VarsMap.from_list changed,VarsMap.from_list(List.map(fun (before,after)->after,before)changed)
  let transfer ?(source_map=[]) ~target_map pairs =
    let enter_source,leave_source=renamings source_map in
    let enter_target,leave_target=renamings target_map in
    {source=VarsSet.from_list(List.map fst pairs);target=VarsSet.from_list(List.map snd pairs);
     enter_source;leave_source;enter_target;leave_target}
  let paired_transfer pairs=transfer ~target_map:pairs pairs
  let pair_bits a b=List.combine (Array.to_list a) (Array.to_list b)
  let field_pairs field=pair_bits field.current field.next
  type loop_shortcut={transitions:string list;max_repetitions:int;variables:int}
  type metrics={mutable images:int;mutable preimages:int;mutable rounds:int;mutable queue_peak:int;mutable merges:int;mutable peak_nodes:int;mutable node_seconds:float;
                mutable overflow_predicates:int;mutable overflow_static_pruned:int;mutable skipped_images:int;
                mutable factored_families:int;mutable factored_transitions:int;mutable factored_factors:int;
                mutable planning_seconds:float;mutable planning_budget_seconds:float;mutable planning_budget_exhausted:bool;
                mutable same_write_unions:int;mutable same_write_merged:int;
                mutable transform_certificates:Transform_contract.t list;
                mutable loop_shortcuts:loop_shortcut list;mutable shortcut_images:int;
                mutable block_power_probes:int;mutable block_power_plans:int;
                mutable block_power_images:int;mutable block_power_hits:int;
                mutable block_power_max:int;
                mutable suffix_probes:int;mutable suffix_successes:int;
                mutable suffix_closures:int;mutable suffix_cache_hits:int}
  let metrics ()={images=0;preimages=0;rounds=0;queue_peak=0;merges=0;peak_nodes=0;node_seconds=0.;
                  overflow_predicates=0;overflow_static_pruned=0;skipped_images=0;factored_families=0;factored_transitions=0;factored_factors=0;
                  planning_seconds=0.;planning_budget_seconds=0.;planning_budget_exhausted=false;transform_certificates=[];
                  same_write_unions=0;same_write_merged=0;
                  loop_shortcuts=[];shortcut_images=0;block_power_probes=0;block_power_plans=0;
                  block_power_images=0;block_power_hits=0;block_power_max=0;
                  suffix_probes=0;suffix_successes=0;suffix_closures=0;suffix_cache_hits=0}
  type assignment_key =
    | Fixed of (int * Layout.assignment) list
    | Fixed_and_moving of (int * Layout.assignment) list * (int * Z.t) list
  type event={provenance:string list;update:local_update;assignment_key:assignment_key option;same_write_union:bool;read_support:int list;write_set:int list;relation:B.t Deferred.t; guard:B.t; overflow:B.t; affected:int list; level:int; id:string}
  type relation_partition={movement:transfer;factors:(B.t Deferred.t * VarsSet.t) array;written:VarsSet.t;relation:B.t Deferred.t;schedule:Symbolic_plan.schedule;expression:Symbolic_plan.relation;state_plan:Symbolic_plan.states;cache_key:string}
  type effect_fusion_stats={before:int;after:int;families:int;fused_transitions:int}
  type model={phase_components:(int * int) list option;phase_image:(event -> B.t -> B.t) option;and_exists_many_bounded:(work:int -> VarsSet.t -> B.t -> B.t array -> B.t array) option;and_exists_many:(VarsSet.t -> B.t -> B.t array -> B.t array) option;and_exists_flip_bounded:(work:int -> VarsSet.t -> int VarsMap.t -> B.t -> B.t -> B.t option) option;and_exists_assign_except:(VarsSet.t -> B.t -> B.t -> B.t -> B.t -> B.t) option;and_exists_assign:(VarsSet.t -> B.t -> B.t -> B.t -> B.t) option;constraint_diagnostics:(string * Yojson.Safe.t) list;preparation_timings:(string * float) list;event_groups:event array array;filter_frontier:bool;relation_partitions:relation_partition list option;explore_events:event array;image_events:event array;preimage_events:event array;effect_fusion_stats:effect_fusion_stats;metrics:metrics;required_variables:int;net:Petri.t;config:Config.t;fields:field array;place_support:int list array;dependency:Dependency.t option;tokens:B.t array Deferred.t array option;reduction:Reduction.t option;bounds:Z.t array;certified:bool array;vars:int list;domain:B.t Deferred.t;initial:B.t;events:event array;global:B.t Deferred.t}

  let current_bits field = field.current
  let transfer_source transfer = transfer.source
  let fixed_values update = update.fixed_values

  let event_id (event:event) = event.id
  let event_update (event:event) = event.update
  let event_relation (event:event) = event.relation
  let event_guard (event:event) = event.guard
  let event_overflow (event:event) = event.overflow
  let event_write_set (event:event) = event.write_set
  let with_event_supports (event:event) ~read_support ~write_set = { event with read_support; write_set }

  let constraint_diagnostics model = model.constraint_diagnostics
  let preparation_timings model = model.preparation_timings
  let event_groups model = model.event_groups
  let phase_component_count model=Option.fold ~none:0 ~some:List.length model.phase_components
  let filters_frontier model = model.filter_frontier
  let relation_partition_count model = Option.fold ~none:0 ~some:List.length model.relation_partitions
  let relation_quantification_masks model = Option.fold ~none:[] ~some:(List.map(fun partition->VarsSet.elements partition.movement.source)) model.relation_partitions
  let relation_partitions model = Option.map(List.map(fun partition->partition.movement,Deferred.force partition.relation))model.relation_partitions
  let explore_events model = model.explore_events
  let image_events model = model.image_events
  let required_variables model = model.required_variables
  let net model = model.net
  let config model = model.config
  let with_block_delta model = {model with config={model.config with strategy="block-delta"}}
  let fields model = model.fields
  let reduction model = model.reduction
  let bounds model = model.bounds
  let vars model = model.vars
  let initial model = model.initial
  let events model = model.events
  let global model = model.global

  let with_fresh_metrics model = { model with metrics = metrics () }
  let images model = model.metrics.images
  let rounds model = model.metrics.rounds
  let queue_peak model = model.metrics.queue_peak
  let merges model = model.metrics.merges
  let node_seconds model = model.metrics.node_seconds
  let overflow_predicates model = model.metrics.overflow_predicates
  let overflow_static_pruned model = model.metrics.overflow_static_pruned
  let skipped_images model = model.metrics.skipped_images
  let loop_shortcuts model = model.metrics.loop_shortcuts
  let shortcut_images model = model.metrics.shortcut_images
  let block_power_metrics model =
    let m=model.metrics in
    ["block_power_probes",`Int m.block_power_probes;"block_power_plans",`Int m.block_power_plans;
     "block_power_images",`Int m.block_power_images;"block_power_hits",`Int m.block_power_hits;
     "block_power_max",`Int m.block_power_max;
     "suffix_probes",`Int m.suffix_probes;"suffix_successes",`Int m.suffix_successes;
     "suffix_closures",`Int m.suffix_closures;"suffix_cache_hits",`Int m.suffix_cache_hits]

  let le bits constant =
    if Z.sign constant<0 then f
    else if Z.numbits constant>Array.length bits then t
    else
      let less=ref f and equal=ref t in
      for i=Array.length bits-1 downto 0 do
        let bit=asserttrue bits.(i) in
        if Z.testbit constant i then less:= !less ||| (!equal &&& not' bit);
        equal:= !equal &&& (if Z.testbit constant i then bit else not' bit)
      done; !less ||| !equal
  let value config bits n =
    if config.Config.encoding="one-hot" then
      if Z.sign n<0 || not(Z.fits_int n) || Z.to_int n>=Array.length bits then f
      else all(Array.to_list(Array.mapi(fun i v->assertvar v (i=Z.to_int n)) bits))
    else if Z.sign n<0 || Z.numbits n>Array.length bits then f
    else Array.to_list(Array.mapi(fun i v->assertvar v (Z.testbit n i)) bits) |> all
  let at_most config bits n =
    if config.Config.encoding="binary" then le bits n
    else Array.to_list(Array.mapi(fun i v->if Z.leq (Z.of_int i) n then asserttrue v else f) bits) |> any
  let compile_legacy ~backend plan (net:Petri.t) (config:Config.t) =
    let {compressed;bounds;groups;width_z;legacy_required=required;_}=plan in
    check_capacity backend "" required;
    let width group=Z.to_int(width_z group) in
    let groups=Array.of_list groups in
    let degree group=Array.fold_left(fun n (tr:Petri.transition)->
      if Array.exists(fun i->Petri.touches tr i)group then n+1 else n) 0 net.transitions in
    if config.order="nupn" && not compressed then begin
      let ids=Nupn.groups net |> List.concat_map Array.to_list |> Array.of_list in
      Array.iteri(fun i p->groups.(i)<-[|p|]) ids
    end else if config.order="interaction" || config.order="hybrid" then
      Array.sort(fun a b->let c=Int.compare(degree b)(degree a) in if c=0 then Int.compare a.(0) b.(0) else c) groups;
    if config.order="leaf-6" || config.order="hybrid" then begin
      (* Pack small, strongly interacting fields into six-variable leaf blocks. *)
      let coupling a b=Array.fold_left(fun n (tr:Petri.transition)->
        let touches group=Array.exists(fun i->Petri.touches tr i)group in
        if touches a && touches b then n+1 else n) 0 net.transitions in
      let remaining=ref(Array.to_list groups) and result=ref [] in
      while !remaining<>[] do
        let seed=List.hd !remaining in remaining:=List.tl !remaining;
        let block=ref[seed] and used=ref(2*width seed) in
        let continue=ref true in
        while !continue do
          let candidates=List.filter(fun g-> !used+2*width g<=6) !remaining in
          match candidates with
          | []->continue:=false
          | xs->
            let score g=List.fold_left(fun n h->n+coupling g h) 0 !block in
            let best=List.fold_left(fun best g->if score g>score best then g else best)(List.hd xs)(List.tl xs) in
            remaining:=List.filter(fun g->g!=best) !remaining;
            block:= !block @ [best];used:= !used+2*width best
        done;
        result:= !result @ !block
      done;
      Array.blit (Array.of_list !result) 0 groups 0 (Array.length groups)
    end;
    let fields=Array.make (Array.length net.places) {current=[||];next=[||];slot=None} in
    let widths=Array.map width groups in
    let bit_order=if List.mem config.order ["bit-interleaved";"transition-interleaved"] then
      Transition_order.bit_interleave widths (Array.init (Array.length groups) Fun.id)
      else Array.to_list(Array.mapi(fun group w->List.init w(fun bit->group,bit))widths)|>List.concat in
    let positions=Array.map(fun w->Array.make w 0)widths in
    List.iteri(fun position (group,bit)->positions.(group).(bit)<-position)bit_order;
    Array.iteri(fun group places->let w=widths.(group) in
      let current=Array.init w(fun b->2*positions.(group).(b))
      and next=Array.init w(fun b->2*positions.(group).(b)+1) in
      Array.iteri(fun slot i->fields.(i)<-{current;next;slot=if compressed then Some(slot+1) else None})places)groups;
    let vars=Array.to_list fields |> List.concat_map(fun x->Array.to_list x.current) |> List.sort_uniq Int.compare in
    let base_config=if compressed then {config with encoding="binary"} else config in
    let place_value fld bits n=match fld.slot with
      | None->value config bits n
      | Some slot->let occupied=value base_config bits (Z.of_int slot) in
        if Z.equal n Z.zero then not' occupied else if Z.equal n Z.one then occupied else f in
    let place_at_most fld _i n=match fld.slot with
      | None->at_most config fld.current n
      | Some _->if Z.sign n<0 then f else if Z.equal n Z.zero then place_value fld fld.current Z.zero else t in
    let field_domain i bits=if config.encoding="binary" then le bits bounds.(i) else
      (* Exactly one bit; pairwise exclusion avoids auxiliary variables. *)
      any (Array.to_list(Array.mapi(fun i _->all(Array.to_list(Array.mapi(fun j v->assertvar v (i=j)) bits))) bits)) in
    let domain=if compressed then all(Array.to_list(Array.map(fun group->le fields.(group.(0)).current (Z.of_int(Array.length group)))groups))
      else all(Array.to_list(Array.mapi(fun i x->field_domain i x.current) fields)) in
    let initial=domain &&& all(Array.to_list(Array.mapi(fun i fld->place_value fld fld.current net.places.(i).initial) fields)) in
    if Array.exists2(fun (p:Petri.place) bound->Z.gt p.initial bound)net.places bounds then
      Status.fail Bound_exceeded "initial marking exceeds bound";
    let group_of_place=Array.make (Array.length fields) 0 in
    Array.iteri(fun group->Array.iter(fun i->group_of_place.(i)<-group))groups;
    let events=Array.map(fun (tr:Petri.transition)->
      let guard=all(List.map(fun (i,pre)->not'(place_at_most fields.(i) i (Z.pred pre)))tr.pre) in
      let affected=ref [] and updates=ref [] and overflow=ref [] and level=ref 0 in
      let changed_groups=if compressed then List.map(fun (i,_)->group_of_place.(i))tr.delta
        |> List.sort_uniq Int.compare else [] in
      let places=if compressed then List.concat_map(fun g->Array.to_list groups.(g))changed_groups
        |> List.sort Int.compare else List.map fst tr.delta in
      List.iter(fun i->
        let fld=fields.(i) and delta=Petri.delta tr i in
        if Z.sign delta>0 then overflow:=not'(place_at_most fld i (Z.sub bounds.(i) delta))::!overflow;
          affected:=i::!affected;level:=max !level (Array.fold_left max 0 fld.current);
          let update=if compressed then
            let old=place_value fld fld.current Z.one and next=place_value fld fld.next Z.one in
            if Z.equal delta Z.zero then eq old next
            else if Z.equal delta Z.one then not' old &&& next
            else if Z.equal delta Z.minus_one then old &&& not' next
            else f
          else if config.encoding="one-hot" then
            any(List.init (Array.length fld.current)(fun n->let output=Z.add(Z.of_int n) delta in
              if Z.sign output<0 || Z.gt output bounds.(i) then f else asserttrue fld.current.(n) &&& value config fld.next output))
          else begin
            (* Addition modulo 2^width, guarded separately against overflow/underflow. *)
            let constant=Z.extract delta 0 (Array.length fld.current) and carry=ref f in
            all(Array.to_list(Array.mapi(fun b x->
              let a=asserttrue x and k=Z.testbit constant b in
              let sum=if k then eq a !carry else not'(eq a !carry) in
              let nextcarry=if k then a ||| !carry else a &&& !carry in
              carry:=nextcarry;eq (asserttrue fld.next.(b)) sum) fld.current))
          end in updates:=update::!updates
      )places;
      let overflow=guard &&& any !overflow in
      List.iter(fun gi->let group=groups.(gi) in
        updates:=le fields.(group.(0)).next (Z.of_int(Array.length group))::!updates)changed_groups;
      let update=Local_relation(paired_transfer(List.concat_map(fun i->field_pairs fields.(i)) !affected)) in
      let relation=guard &&& not' overflow &&& all !updates in
      {provenance=[tr.id];update;assignment_key=None;same_write_union=false;read_support=[];write_set=[];id=tr.id;guard;overflow;relation=Deferred.of_value relation;affected= !affected;level= !level}
    ) net.transitions in
    let full_relation (e:event)=Deferred.force e.relation &&& all(Array.to_list(Array.mapi(fun i fld->
      if List.mem i e.affected then t else all(List.map2 equal_var (Array.to_list fld.current) (Array.to_list fld.next)))fields)) in
    let global=defer(fun ()->any(Array.to_list(Array.map full_relation events))) in
    let place_support=Array.map(fun field->Array.to_list field.current)fields in
    {phase_components=None;phase_image=None;and_exists_many_bounded=None;and_exists_many=None;and_exists_flip_bounded=None;and_exists_assign_except=None;and_exists_assign=None;constraint_diagnostics=[];preparation_timings=[];event_groups=[||];filter_frontier=false;relation_partitions=None;explore_events=events;image_events=events;preimage_events=events;effect_fusion_stats={before=Array.length events;after=Array.length events;families=0;fused_transitions=0};metrics=metrics();required_variables=2*List.length vars;net;config;fields;place_support;dependency=None;tokens=None;reduction=None;bounds;certified=Array.make(Array.length bounds)false;vars;domain=Deferred.of_value domain;initial;events;global}
  (* Logical token bits keep the original places visible after elimination. *)
  let domain model=Deferred.force model.domain
  let token_bits_cached model i =
    match model.tokens with None -> false | Some tokens -> Deferred.is_val tokens.(i)

  let token_bits model i = match model.tokens with
    | Some tokens->Deferred.force tokens.(i)
    | None->let fld=model.fields.(i) in match fld.slot with
      | Some slot->[|value {model.config with encoding="binary"} fld.current (Z.of_int slot)|]
      | None when model.config.encoding="binary"->Array.map asserttrue fld.current
      | None->Array.init(max 1(Z.numbits model.config.bound))(fun bit->
        any(Array.to_list(Array.mapi(fun n v->if Z.testbit(Z.of_int n)bit then asserttrue v else f)fld.current)))
  let assignment_fusion_json model =
    let before=Array.length model.explore_events and after=Array.length model.image_events in
    let partitions=Option.fold ~none:0 ~some:List.length model.relation_partitions in
    let plans=Option.fold ~none:[] ~some:(fun plans->List.map(fun plan->
      let factors=Array.mapi(fun i (_,support)->{Symbolic_plan.label="factor-"^string_of_int i;
        support=VarsSet.elements support})plan.factors in
      `Assoc["cache_key",`String plan.cache_key;
        "relation",Symbolic_plan.relation_to_json plan.expression;
        "states",Symbolic_plan.states_to_json plan.state_plan;
        "schedule",Symbolic_plan.support_stats plan.schedule factors])plans)model.relation_partitions in
    `Assoc["events_before",`Int before;"events_after",`Int after;"merged_events",`Int(before-after);
      "same_write_unions",`Int model.metrics.same_write_unions;
      "same_write_merged_events",`Int model.metrics.same_write_merged;
      "relation_partitions",`Int partitions;"factored_families",`Int model.metrics.factored_families;
      "factored_transitions",`Int model.metrics.factored_transitions;"factored_factors",`Int model.metrics.factored_factors;
      "planning_seconds",`Float model.metrics.planning_seconds;
      "planning_budget_seconds",`Float model.metrics.planning_budget_seconds;
      "planning_budget_exhausted",`Bool model.metrics.planning_budget_exhausted;
      "dependency_version",(match model.dependency with None->`Null | Some dependency->`String(Dependency.version dependency));
      "plans",`List plans;
      "transformations",`List(List.rev_map Transform_contract.to_json model.metrics.transform_certificates);
      "preimage_effect_fusion",`Assoc["enabled",`Bool model.config.effect_fusion;
        "events_before",`Int model.effect_fusion_stats.before;"events_after",`Int model.effect_fusion_stats.after;
        "families",`Int model.effect_fusion_stats.families;"transitions",`Int model.effect_fusion_stats.fused_transitions]]

end
