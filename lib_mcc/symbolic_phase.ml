
module Make (B : Robdds.Intf.S with type var = int) = struct
  open B
  open Symbolic_model.Make(B)
  open Symbolic_arithmetic.Make(B)
  open Symbolic_image.Make(B)
  open Symbolic_explore.Make(B)
  include Symbolic_phase_types.Make(B)
  module Certificate = Symbolic_phase_certificate.Make(B)
  module Population = Symbolic_phase_population.Make(B)
  let explore_phase_auxiliary ~check ~budget
      ?(application_budget=fun run->run ~check;true)
      ?retry_application_budget ?(renew_budget=ignore)
      ?(materialization_budget=fun run->run ~check;true)
      ?(compaction_budget=fun _->false)
      ?(population_budget=application_budget)
      ?(persistent_population=false)
      ?(and_exists_many=fun mask root sources->Array.map (and_exists mask root) sources)
      ?(on_compact_closure=ignore)
      ?(on_compaction=ignore) ?(phase_symmetries=[]) ?(phase_fixed=[])
      ?(measure_nodes=fun _->None)
      ?(variable_limit=Config.variable_capacity Config.C68mt) ~intersects ~on_round
      ?(on_auxiliary=fun _ _->()) model =
    let restore_check=check in
    let active=VarsSet.from_list model.vars in
    let by_id=Hashtbl.create (Array.length model.explore_events) in
    Array.iter(fun event->Hashtbl.add by_id event.id event)model.explore_events;
    let transitions=Hashtbl.create (Array.length model.net.transitions) in
    Array.iter(fun (tr:Petri.transition)->Hashtbl.add transitions tr.id tr)model.net.transitions;
    let independent_predicate mask predicate=equals predicate (remove_variables mask predicate) in
    let predicate_support mask event=
      independent_predicate mask event.guard && independent_predicate mask event.overflow &&
      match event.update with
      | Simple update->independent_predicate mask update.condition && independent_predicate mask update.assigned
      | _->true in
    let event_support event =
      let tr=Hashtbl.find transitions event.id in
      let writes=VarsSet.inter active (VarsSet.from_list event.write_set) in
      let declared=VarsSet.inter active (VarsSet.from_list(event.read_support@event.write_set)) in
      let conservative=VarsSet.union declared (VarsSet.inter active (VarsSet.from_list
        (List.concat_map(fun p->model.place_support.(p) @ Array.to_list model.fields.(p).current)
          (Petri.Arcs.touched tr)))) in
      (* Reduced local relations read the old values of their written
         fields and the guard/overflow predicates. The phase may have fixed
         a touched place whose old reconstruction depended on other fields.
         Check these predicates before dropping such conservative reads. *)
      if Option.is_some model.reduction && Config.local_relation model.config then
        if predicate_support (VarsSet.diff active writes) event then writes
        else if predicate_support (VarsSet.diff active declared) event then declared
        else conservative
      else conservative in
    let components=Option.value ~default:[] model.phase_components |> List.map(fun(first,past)->
      check();
      let events=Array.sub model.event_groups first (past-first) |> Array.to_list
        |> List.concat_map Array.to_list
        |> List.concat_map(fun event->event.provenance)
        |> List.sort_uniq String.compare |> List.map(Hashtbl.find by_id) in
      let support=List.fold_left(fun support event->check();
        VarsSet.union support (event_support event))VarsSet.empty events in
      first,past,events,support) in
    let uses=Hashtbl.create (List.length model.vars) in
    let written=Array.fold_left(fun written event->
      VarsSet.union written (VarsSet.from_list event.write_set))VarsSet.empty model.explore_events in
    List.iter(fun(_,_,_,support)->VarsSet.iter(fun v->
      Hashtbl.replace uses v (1+Option.value ~default:0 (Hashtbl.find_opt uses v)))support)components;
    (* An additive field must have a certified bound, no internal reader
       and no guard or overflow predicate depending on its old value.
       Arithmetic on a stored binary counter is independent of the other
       stored fields of the transition. *)
    let additive=match model.reduction with
      | Some reduction when model.config.encoding="binary"->
        let read=Array.make (Array.length model.net.places) false in
        let decreasing=Array.make (Array.length model.net.places) false in
        Array.iter(fun event->
          check();
          let tr=Hashtbl.find transitions event.id in
          List.iter(fun(p,_)->read.(p)<-true)tr.Petri.pre;
          List.iter(fun(p,d)->if Z.sign d<0 then decreasing.(p)<-true)tr.delta)model.explore_events;
        Array.to_list(Reduction.groups reduction) |> List.filter_map(fun group->
          check();
          let p=group.Reduction.places.(0) in
          let all_bits=Array.to_list model.fields.(p).current in
          let bits=List.filter(fun v->VarsSet.mem v active)all_bits in
          if group.kind<>Reduction.Counter || read.(p) || decreasing.(p) ||
             not (Reduction.invariant_bounds reduction).(p) || bits=[] ||
             bits<>List.take (List.length bits) all_bits ||
             not(List.exists(fun v->Option.value ~default:0 (Hashtbl.find_opt uses v)>1)bits)
          then None else
          let mask=VarsSet.from_list bits in
          let independent event=check();
            equals event.guard (remove_variables mask event.guard) &&
            equals event.overflow (remove_variables mask event.overflow) in
          if List.for_all(fun(_,_,events,support)->
            VarsSet.disjoint mask support || List.for_all independent events)components then
            let counter=(Reduction.counters reduction).(p) in
            let cap=Z.min (Reduction.counter_bound counter model.bounds.(p))
              (Z.pred(Z.shift_left Z.one(List.length bits))) in
            Some {place=p;bits;cap;counter}
          else None)
      | _->[] in
    let additive_mask=VarsSet.from_list(List.concat_map(fun counter->counter.bits)additive) in
    let shared=Hashtbl.fold(fun v count shared->
      if count>1 then VarsSet.add v shared else shared)uses VarsSet.empty in
    let shared=VarsSet.diff shared additive_mask in
    let shared_written=VarsSet.inter shared written in
    (* Encoded fields may straddle otherwise independent Petri components.
       Close connected clusters together, excluding additive outputs which
       can instead be accumulated as integers. The bounded proof below
       determines whether a merged local graph is tractable; preserve the
       original groups for a retry if it is not. *)
    let clusters=Hashtbl.create 32 in
    let supports=Array.of_list(List.map(fun(_,_,_,support)->
      VarsSet.elements(VarsSet.inter support shared_written))components) in
    let labels=Event_components.labels ~check ~vertices:model.required_variables supports in
    List.iteri(fun i component->
      let label=if supports.(i)=[] then -(i+1) else labels.(i) in
      Hashtbl.replace clusters label (component::Option.value ~default:[] (Hashtbl.find_opt clusters label)))components;
    let clusters=Hashtbl.to_seq_values clusters |> Seq.map List.rev |> List.of_seq |>
      List.sort(fun a b->let first (i,_,_,_)=i in compare (first(List.hd a)) (first(List.hd b))) in
    let original_components=List.length components in
    let fallback_ranges=Hashtbl.create 32 and fallback_members=Hashtbl.create 32 in
    let offset=ref 0 and groups=ref [] in
    let components=List.map(fun cluster->
      let first= !offset in
      let ranges=List.map(fun(a,b,_,_)->
        let start= !offset in offset:=start+b-a;
        groups:=Array.sub model.event_groups a (b-a)::!groups;
        start,!offset)cluster in
      let past= !offset in
      Hashtbl.add fallback_ranges (first,past) ranges;
      if List.length cluster>1 then Hashtbl.add fallback_members (first,past)
        (List.map2(fun(_,_,events,support)(a,b)->a,b,events,support)cluster ranges);
      let events=List.concat_map(fun(_,_,events,_)->events)cluster in
      let support=List.fold_left(fun set (_,_,_,support)->VarsSet.union set support)VarsSet.empty cluster in
      first,past,events,support)clusters in
    let model=if Option.is_none model.phase_components then model else
      {model with event_groups=Array.concat(List.rev !groups);
        phase_components=Some(List.map(fun(a,b,_,_)->a,b)components)} in
    Hashtbl.clear uses;
    List.iter(fun(_,_,_,support)->VarsSet.iter(fun v->
      Hashtbl.replace uses v (1+Option.value ~default:0 (Hashtbl.find_opt uses v)))support)components;
    let shared=Hashtbl.fold(fun v count shared->
      if count>1 then VarsSet.add v shared else shared)uses VarsSet.empty |> fun set->VarsSet.diff set additive_mask in
    let shared_written=VarsSet.inter shared written in
    let shared_read_only=VarsSet.diff shared written in
    let independent support=VarsSet.disjoint shared_written support in
    let component_counters support=List.filter(fun counter->
      List.exists(fun v->VarsSet.mem v support)counter.bits)additive in
    let shape events support=
      VarsSet.cardinal(VarsSet.diff support additive_mask),List.length events,
      List.map(fun c->c.cap)(component_counters support) in
    let shapes=Hashtbl.create 32 in
    let register_shape (_,_,events,support)=
      let key=shape events support in
      Hashtbl.replace shapes key (1+Option.value ~default:0 (Hashtbl.find_opt shapes key)) in
    List.iter register_shape components;
    Hashtbl.iter(fun _ members->List.iter register_shape members)fallback_members;
    let root=ref (Packed model.initial) and variables=ref active and restore=ref [] and translate=ref [] in
    let populations=ref [] and decoding_supports=ref [] in
    let next_population_variable=ref model.required_variables in
    (* Each application preserves its exact correlations inside every
       counter slice, even if other encoded component supports overlap.
       Keep the binary representation for large counter products. *)
    let can_factor=additive<>[] &&
      Z.leq (List.fold_left(fun size c->Z.mul size (Z.succ c.cap))Z.one additive) (Z.of_int 256) in
    let counter_cube values=all(List.concat(List.map2(fun counter value->
      List.mapi(fun bit v->assertvar v (Z.testbit value bit))counter.bits)additive values)) in
    let materialize ~check = function
      | Packed root->root
      | Factored slices->List.fold_left(fun root (values,slice)->
        check();root ||| (slice &&& counter_cube values))f slices in
    let diagrams = function Packed root->[root] | Factored slices->List.map snd slices in
    let project_seed ~check support =
      let mask=VarsSet.diff !variables support in
      List.fold_left(fun result diagram->
        check();result ||| remove_variables mask diagram)f (diagrams !root) in
    let attempted=ref 0 and proved=ref 0 and codes=ref 0 and removed=ref 0
    and absorbing=ref 0 and excluded=ref 0 and seconds=ref 0.
    and weighted=ref 0 and increments=ref 0
    and discovered=ref 0 and rebuilt=ref 0 and reused=ref 0
    and proof_seconds=ref 0. and application_seconds=ref 0.
    and application_attempts=ref 0 and application_retries=ref 0
    and application_expired=ref 0 and application_skipped=ref 0
    and application_inconclusive=ref 0
    and saved_events=ref 0 and saved_nodes=ref 0
    and measured_applications=ref 0 and slice_applications=ref 0 and peak_slices=ref 0
    and materialization_seconds=ref 0. and rolled_back=ref 0
    and weighted_certificates=ref 0 and weighted_attempts=ref 0
    and revalidated=ref 0 and reproved=ref 0
    and resumed_jobs=ref 0 and partial_jobs=ref 0 and retained_images=ref 0
    and compact_pending_count=ref 0 and compact_fallback_closed=ref 0 and compact_fallback_rounds=ref 0
    and compact_only=ref 0 and precompacted=ref 0 and compaction_seconds=ref 0.
    and symmetry_groups=ref 0 and symmetry_members=ref 0
    and symmetry_attempts=ref 0 and symmetry_orbits=ref 0
    and symmetry_expired=ref 0 and symmetry_inconclusive=ref 0
    and symmetry_incomplete_orbits=ref 0 and symmetry_splits=ref 0
    and permutation_attempts=ref 0 and permutation_hits=ref 0
    and population_resumes=ref 0 and shared_orbits=ref 0 and post_compact_attempts=ref 0
    and population_capacity_growths=ref 0 and population_memory_stops=ref 0
    and population_memo_roots_peak=ref 0 and population_table_peak=ref 0
    and population_partial_fallbacks=ref 0 and population_retry_certificates=ref 0
    and population_partial_retained=ref 0
    and persistent_groups=ref 0 and population_saved_bits=ref 0 in
    let cache=Hashtbl.create 32 in
    let next_certificate=ref 0 in
    let allocated=VarsSet.union active (VarsSet.from_list(List.init model.required_variables Fun.id)) in
    let remaining=ref [] in
    let details ()=["phase_auxiliary_candidates",`Int !attempted;
      "phase_auxiliary_proved",`Int !proved;
      "phase_auxiliary_local_states",`Int !codes;
      "phase_auxiliary_absorbing_states",`Int !absorbing;
      "phase_auxiliary_excluded_events",`Int !excluded;
      "phase_auxiliary_bits_removed",`Int !removed;
      "phase_auxiliary_seconds",`Float !seconds;
      "phase_auxiliary_certificates",`Int !discovered;
      "phase_auxiliary_certificates_built",`Int !rebuilt;
      "phase_auxiliary_cache_hits",`Int !reused;
      "phase_auxiliary_proof_seconds",`Float !proof_seconds;
      "phase_auxiliary_application_seconds",`Float !application_seconds;
      "phase_auxiliary_application_attempts",`Int !application_attempts;
      "phase_auxiliary_application_abandoned",`Int(!discovered- !proved);
      "phase_auxiliary_application_retries",`Int !application_retries;
      "phase_auxiliary_application_expired",`Int !application_expired;
      "phase_auxiliary_application_skipped",`Int !application_skipped;
      "phase_auxiliary_application_inconclusive",`Int !application_inconclusive;
      "phase_auxiliary_resumed_jobs",`Int !resumed_jobs;
      "phase_auxiliary_partial_jobs",`Int !partial_jobs;
      "phase_auxiliary_retained_images",`Int !retained_images;
      "phase_auxiliary_compact_pending",`Int !compact_pending_count;
      "phase_auxiliary_compact_fallback_closed",`Int !compact_fallback_closed;
      "phase_auxiliary_compact_fallback_rounds",`Int !compact_fallback_rounds;
      "phase_auxiliary_compaction_only",`Int !compact_only;
      "phase_auxiliary_precompacted",`Int !precompacted;
      "phase_auxiliary_compaction_seconds",`Float !compaction_seconds;
      "phase_auxiliary_symmetry_groups",`Int !symmetry_groups;
      "phase_auxiliary_symmetry_members",`Int !symmetry_members;
      "phase_auxiliary_symmetry_attempts",`Int !symmetry_attempts;
      "phase_auxiliary_symmetry_orbits",`Int !symmetry_orbits;
      "phase_auxiliary_symmetry_expired",`Int !symmetry_expired;
      "phase_auxiliary_symmetry_inconclusive",`Int !symmetry_inconclusive;
      "phase_auxiliary_symmetry_incomplete_orbits",`Int !symmetry_incomplete_orbits;
      "phase_auxiliary_symmetry_splits",`Int !symmetry_splits;
      "phase_auxiliary_population_resumes",`Int !population_resumes;
      "phase_auxiliary_shared_orbits",`Int !shared_orbits;
      "phase_auxiliary_population_capacity_growths",`Int !population_capacity_growths;
      "phase_auxiliary_population_memory_stops",`Int !population_memory_stops;
      "phase_auxiliary_population_memo_roots_peak",`Int !population_memo_roots_peak;
      "phase_auxiliary_population_table_peak",`Int !population_table_peak;
      "phase_auxiliary_population_partial_fallbacks",`Int !population_partial_fallbacks;
      "phase_auxiliary_population_retry_certificates",`Int !population_retry_certificates;
      "phase_auxiliary_population_partial_retained",`Int !population_partial_retained;
      "phase_auxiliary_persistent_populations",`Int !persistent_groups;
      "phase_auxiliary_population_bits_removed",`Int !population_saved_bits;
      "phase_auxiliary_post_compact_attempts",`Int !post_compact_attempts;
      "phase_auxiliary_permutation_attempts",`Int !permutation_attempts;
      "phase_auxiliary_permutation_hits",`Int !permutation_hits;
      "phase_auxiliary_closed_events",`Int !saved_events;
      "phase_auxiliary_nodes_removed",`Int !saved_nodes;
      "phase_auxiliary_measured_applications",`Int !measured_applications;
      "phase_auxiliary_factored_applications",`Int !slice_applications;
      "phase_auxiliary_peak_counter_slices",`Int !peak_slices;
      "phase_auxiliary_materialization_seconds",`Float !materialization_seconds;
      "phase_auxiliary_factorization_rolled_back",`Int !rolled_back;
      "phase_auxiliary_factorization_eligible",`Bool can_factor;
      "phase_auxiliary_merged_components",`Int(original_components-List.length components);
      "phase_auxiliary_components_after_merge",`Int(List.length components);
      "phase_auxiliary_independent_components",`Int(List.fold_left(fun n (_,_,_,support)->
        if independent support then n+1 else n)0 components);
      "phase_auxiliary_shared_read_only_bits",`Int(VarsSet.cardinal shared_read_only);
      "phase_auxiliary_shared_written_bits",`Int(VarsSet.cardinal shared_written);
      "phase_auxiliary_weighted_certificates",`Int !weighted_certificates;
      "phase_auxiliary_weighted_attempts",`Int !weighted_attempts;
      "phase_auxiliary_revalidated_certificates",`Int !revalidated;
      "phase_auxiliary_reproved_certificates",`Int !reproved;
      "phase_auxiliary_shared_counters",`List(List.map(fun c->`String model.net.places.(c.place).id)additive);
      "phase_auxiliary_weighted_components",`Int !weighted;
      "phase_auxiliary_increment_cases",`Int !increments;
      "phase_auxiliary_fallback_components",`Int(List.length !remaining)] in
    let context = Certificate.context ~active ~additive_mask ~component_counters ~independent ~model ~project_seed ~shared_read_only ~transitions in
    (* Normalize the projected transition semantics, including the entry
       set, under the order-preserving renaming of local coordinates.
       Fixed assignments have a cheap signature. For a relational update,
       snapshot its written input bits and take an actual projected image
       to verify the complete input/output relation. *)
    let signature = Certificate.signature ~additive_mask ~allocated ~model ~variable_limit in
    let same_signature = Certificate.same_signature  in
    let discover = Certificate.discover ~additive_mask ~intersects ~model ~next_certificate in
    (* The phase stabilizer acts on original place indices, independently
       of the numerical order chosen for their stored fields. Link complete
       local transition sets under those certified permutations. *)
    let event_signature = Certificate.event_signature ~transitions in
    let links=Hashtbl.create 32 and sources=Hashtbl.create 32 in
    let place_count=Array.length model.net.places in
    if phase_symmetries<>[] then begin
      let classes=Hashtbl.create 32 in
      List.iter(fun(a,b,events,support)->check();
        if independent support then begin
          let signature=event_signature Fun.id events in
          Hashtbl.replace classes signature ((a,b)::Option.value ~default:[](Hashtbl.find_opt classes signature))
        end)components;
      List.iter(fun(a,b,events,support)->check();
        if independent support then begin
          let peers=List.filter_map(fun map->
            check();
            match Hashtbl.find_opt classes (event_signature (Array.get map) events) with
            | Some [peer] when peer<>(a,b)->Some(peer,map)
            | _->None)phase_symmetries in
          Hashtbl.replace links (a,b) peers
        end)components
    end;
    let register_symmetry = Certificate.register_symmetry ~check ~links ~place_count ~sources in
    let fixed=VarsMap.from_list phase_fixed in
    let transport = Certificate.transport ~active ~additive_mask ~fixed ~intersects ~model ~permutation_attempts ~permutation_hits ~place_count in
    let prove = Certificate.prove ~cache ~context ~discover ~same_signature ~shape ~shapes ~signature ~sources ~transport in
    let make_encoding = Certificate.make_encoding ~and_exists_many ~restore_check in
    let map_root = Population.map_root  in
        (* Shift an existing encoded counter by the exact path increment.
           The two roots keep the carry separated while visiting its bits
           from least to most significant, preserving all other variables. *)
    let shift_bits = Population.shift_bits ~intersects in
    let shift = Population.shift ~shift_bits in
    let split = Population.split ~additive ~additive_mask ~and_exists_many ~variables in
    let histogram_value = Population.histogram_value  in
    let expand_member = Population.expand_member ~histogram_value ~shift_bits in
    let expand_block = Population.expand_block ~expand_member in
    let expand_populations = Population.expand_populations ~expand_block in
    let weighted_count = Population.weighted_count ~and_exists_many ~histogram_value in
    let compile_groups = Population.compile_groups  in
    (* A job retains its original source, the current source group and the
       accumulated images. Each target commits independently. The source is
       included in the accumulator, so every checkpoint is a reachable
       partial closure in the chosen coordinates. *)
    let start_job = Population.start_job ~additive ~and_exists_many ~can_factor ~shift ~split in
    let roots_equal = Population.roots_equal  in
    (* Prefer projections with more bits per event. Abandon a proof on its
       own budget and retain the original symbolic component in that case. *)
    let ordered=List.stable_sort(fun(_,_,a,x)(_,_,b,y)->
      Int.compare (VarsSet.cardinal y * max 1 (List.length a))
        (VarsSet.cardinal x * max 1 (List.length b)))components in
    let candidates=ref [] and deferred=ref [] in
    let factored_ranges=ref [] and rollback=ref (fun()->()) in
    let current_nodes=ref None in
    let structural_gain ctx certificate =
      let compact_bits=if ctx.independent then
        max 0 (VarsSet.cardinal ctx.private_support-Z.numbits(Z.of_int(Array.length certificate.patterns-1)))
        else 0 in
      float_of_int(List.length ctx.events)/.float_of_int(max 1 (Array.length model.explore_events)) +.
      float_of_int compact_bits/.float_of_int(max 1 (List.length model.vars)) in
    let priority (_,ctx,certificate) =
      let gain=Option.value ~default:(structural_gain ctx certificate) certificate.application_gain in
      let estimate=0.05+.0.01*.float_of_int certificate.complexity in
      let estimate=if ctx.counters=[] || can_factor then estimate else estimate*.2. in
      let cost=Option.value ~default:estimate certificate.application_cost in
      gain/.max 0.001 cost in
    let compact_pending=ref [] in
    let existing_encoding range =
      List.find_map(fun(key,_,_,encoding)->if key=range then Some encoding else None)!compact_pending in
    let current_encoding encoding={encoding with original_patterns=encoding.local_patterns} in
    let finish_pending range =
      if Option.is_some(existing_encoding range) then begin
        compact_pending:=List.filter(fun(key,_,_,_)->key<>range)!compact_pending;
        decr compact_pending_count
      end in
    let install_checkpoint previous next =
      match previous,next with
      | Packed _,Factored _->
        let vars= !variables and decoders= !restore and encoders= !translate
        and pending= !compact_pending and blocks= !populations and decoding= !decoding_supports
        and next_variable= !next_population_variable in
        let metrics=List.map(fun counter->counter,!counter)
          [proved;codes;absorbing;excluded;removed;weighted;increments;saved_events;saved_nodes;
           compact_pending_count;symmetry_groups;symmetry_members;symmetry_orbits;
           partial_jobs;retained_images;population_partial_retained;persistent_groups;population_saved_bits] in
        rollback:=(fun()->
          root:=previous;variables:=vars;restore:=decoders;translate:=encoders;
          populations:=blocks;decoding_supports:=decoding;next_population_variable:=next_variable;
          compact_pending:=pending;
          List.iter(fun(counter,value)->counter:=value)metrics)
      | _->() in
    let install_encoding ctx encoding =
      Option.iter(fun(decode,encode)->
        restore:=decode::!restore;translate:=encode::!translate;
        decoding_supports:=(ctx.private_support,decode)::!decoding_supports;
        removed:= !removed+VarsSet.cardinal ctx.private_support-List.length encoding.target_vars;
        variables:=VarsSet.union (VarsSet.diff !variables ctx.private_support)
          (VarsSet.from_list encoding.target_vars))encoding.recoding in
    let install_root range next =
      install_checkpoint !root next;
      root:=next;
      match next with
      | Factored slices->
        factored_ranges:=range::!factored_ranges;
        peak_slices:=max !peak_slices (List.length slices);true
      | Packed _->false in
    let commit_full ctx certificate factored cases =
      incr proved;codes:= !codes+Array.length certificate.patterns;
      absorbing:= !absorbing+certificate.terminal;excluded:= !excluded+certificate.pruned;
      saved_events:= !saved_events+List.length ctx.events;
      if factored then incr slice_applications;
      if ctx.counters<>[] then begin incr weighted;increments:= !increments+cases end in
    let report_gain ctx certificate encoding previous next factored elapsed =
      let compact_bits=match encoding.recoding with
        | None->0 | Some _->VarsSet.cardinal ctx.private_support-List.length encoding.target_vars in
      let gain=float_of_int(List.length ctx.events)/.float_of_int(max 1 (Array.length model.explore_events)) +.
        float_of_int compact_bits/.float_of_int(max 1 (List.length model.vars)) in
      let measure_started=Unix.gettimeofday() in
      let previous_nodes=match !current_nodes with Some _ as n->n | None->measure_nodes (diagrams previous) in
      let next_nodes=measure_nodes (diagrams next) in
      current_nodes:=next_nodes;
      let node_gain=match previous,next,previous_nodes,next_nodes with
        | Packed _,Packed _,Some before,Some after
        | Factored _,Factored _,Some before,Some after->
          incr measured_applications;
          let difference=max 0 (before-after) in
          saved_nodes:= !saved_nodes+difference;
          float_of_int difference/.float_of_int(max 1 before)
        | _->0. in
      let sampling=Unix.gettimeofday()-.measure_started in
      application_seconds:= !application_seconds+.sampling;seconds:= !seconds+.sampling;
      let cost=max 0.001 (elapsed+.sampling) in
      certificate.application_cost<-Some cost;
      certificate.application_gain<-Some(gain+.node_gain);
      renew_budget (`Application ((gain+.node_gain)/.cost,factored));
      on_round model.metrics.rounds in
    let apply_certificate ?(revalidate=false) ~retry run range ctx certificate =
      let started=Unix.gettimeofday() in
      let already_compact=existing_encoding range in
      let prepared=ref None and job=ref None and attempted=ref false and invalid=ref false in
      let work ~check =
        try
          let ctx,certificate,encoding,input=match !prepared with
            | Some prepared->prepared
            | None->
              let ctx,certificate=if ctx.independent && not revalidate then ctx,certificate else begin
                incr revalidated;
                let seed=project_seed ~check ctx.support in
                if equals seed ctx.seed then ctx,certificate
                else begin incr reproved;let ctx={ctx with seed} in ctx,discover ~check ctx end
              end in
              let encoding,input=match already_compact with
                | Some encoding->current_encoding encoding,!root
                | None->
                  let encoding=make_encoding ~check ctx certificate in
                  let input=match encoding.encode_seed with
                    | None-> !root | Some encode->map_root ~check encode !root in
                  encoding,input in
              let value=ctx,certificate,encoding,input in
              prepared:=Some value;value in
          let current=match !job with
            | Some job->job
            | None->
              let groups=compile_groups ~check encoding certificate.closures in
              let current=start_job ~check ~factor:true ~counters:ctx.counters
                ~mask:encoding.local_mask ~groups input in
              job:=Some current;current in
          current.advance ~check
        with Inconclusive->invalid:=true in
      let attempt ~retry run =
        let entered=ref false in
        let finished=run(fun ~check->
          entered:=true;attempted:=true;incr application_attempts;
          if retry then incr application_retries;
          if retry && Option.fold ~none:false ~some:(fun current->current.committed ()>0)!job then
            incr resumed_jobs;
          if ctx.counters<>[] then incr weighted_attempts;
          work ~check) in
        if not finished then begin
          if !entered then incr application_expired else incr application_skipped
        end;
        finished in
      let finished=attempt ~retry run in
      (* Resume immediately against the same immutable source. Other
         components must not advance before this suspended job resumes. *)
      let finished=match finished,!job,retry_application_budget with
        | false,Some current,Some resume when not retry && not !invalid &&
            current.committed ()>0 && not(current.finished ())->
          attempt ~retry:true resume
        | _->finished in
      let elapsed=Unix.gettimeofday()-.started in
      application_seconds:= !application_seconds+.elapsed;seconds:= !seconds+.elapsed;
      match !prepared,!job with
      | Some(ctx,certificate,encoding,_),Some current when not !invalid && current.finished ()->
        let previous= !root in
        let next=current.partial () in
        let factored=install_root range next in
        if Option.is_none already_compact then install_encoding ctx encoding else finish_pending range;
        commit_full ctx certificate factored current.increment_cases;
        let gain_encoding=if Option.is_some already_compact then {encoding with recoding=None} else encoding in
        report_gain ctx certificate gain_encoding previous next factored elapsed;
        `Applied
      | Some(ctx,certificate,encoding,input),current
          when not !invalid && (Option.is_some encoding.recoding ||
            Option.fold ~none:false ~some:(fun job->job.committed ()>0)current)->
        let next=Option.fold ~none:input ~some:(fun job->job.partial ())current in
        ignore(install_root range next);
        if Option.is_none already_compact then install_encoding ctx encoding;
        current_nodes:=None;
        incr partial_jobs;
        retained_images:= !retained_images+Option.fold ~none:0 ~some:(fun job->job.committed ())current;
        (match encoding.recoding with
        | Some _->if Option.is_none already_compact then begin
            compact_pending:=(range,ctx,certificate,encoding)::!compact_pending;
            incr compact_pending_count
          end
        | None->remaining:=range::!remaining);
        `Retained
      | _ when Option.is_some already_compact->
        if !invalid then incr application_inconclusive;
        `Retained
      | _->
        if !invalid || finished then begin incr application_inconclusive;`Failed end
        else begin
          if !attempted then
            certificate.application_cost<-Some(max (Option.value ~default:0. certificate.application_cost) (1.5*.elapsed));
          `Deferred
        end in
    let process (range,ctx,certificate) =
      match apply_certificate ~retry:false application_budget range ctx certificate with
      | `Applied->()
      | `Retained when Option.is_some retry_application_budget && Option.is_some(existing_encoding range)->
        deferred:=(range,ctx,certificate)::!deferred
      | `Retained->()
      | `Deferred when Option.is_some retry_application_budget->
        deferred:=(range,ctx,certificate)::!deferred
      | `Deferred | `Failed->remaining:=range::!remaining in
    let rec discover_component ~force_dependent (first,past,events,support)=
      check();
      let started=Unix.gettimeofday() in
      let candidate=ref None in
      let finished=budget(fun ~check->
        incr attempted;
        try candidate:=Some(prove ~check ~force_dependent (first,past) events support) with Inconclusive->()) in
      let elapsed=Unix.gettimeofday()-.started in
      proof_seconds:= !proof_seconds+.elapsed;seconds:= !seconds+.elapsed;
      (match if finished then !candidate else None with
        | None->
          (match Hashtbl.find_opt fallback_members (first,past) with
          | Some members->List.iter(discover_component ~force_dependent:true)members
          | None->remaining:=(first,past)::!remaining)
        | Some(ctx,certificate,hit)->
          incr discovered;
          if hit then incr reused else incr rebuilt;
          if ctx.counters<>[] then incr weighted_certificates;
          renew_budget `Proof;
          register_symmetry (first,past) ctx certificate;
          candidates:=((first,past),ctx,certificate)::!candidates);
      let key=shape events support in
      let pending=Hashtbl.find shapes key-1 in
      Hashtbl.replace shapes key pending;
      if pending=0 then Hashtbl.remove cache key;
      on_auxiliary "proofs" (details ()) in
    List.iter(discover_component ~force_dependent:false)ordered;
    Hashtbl.clear cache;
    (* Discover every candidate before application spends any of the shared
       credit. For overlapping writable supports, the projected entry set
       is checked again (and the certificate rebuilt if it has changed).
       Rank the remaining certificates using costs measured on their peers. *)
    (* Equal normalized certificates give a certified local symmetry.
       For a population of private components, quotient each incoming
       marking by the histogram of its local entry codes. Extract fibres
       through shared residual diagrams and certify their full orbits using
       exact cardinalities before closing them. When histogram coordinates
       are retained, the final counts use their multinomial weights. *)
    let population_memory=lazy(Property_schedule.memory_reader ()) in
    let population_memory_limit=Config.memory_bytes model.config.memory / 4 * 3 in
    let start_population = Population.start_population { Population.additive = additive; and_exists_many; can_factor;
      current_encoding; existing_encoding; histogram_value; intersects; make_encoding; next_population_variable;
      persistent_population; population_capacity_growths; population_memo_roots_peak; population_memory;
      population_memory_limit; population_memory_stops; population_table_peak; root; shared_orbits; shift; shift_bits;
      split; symmetry_incomplete_orbits; variable_limit; variables } in
    let population_eligible = Population.population_eligible  in
    let same_population = Population.same_population ~population_eligible in
    let try_population = Population.try_population { Population.application_seconds = application_seconds;
      commit_full; current_nodes; diagrams; existing_encoding; factored_ranges; finish_pending; increments;
      install_checkpoint; install_encoding; measure_nodes; model; next_population_variable; on_round; partial_jobs;
      peak_slices; persistent_groups; population_budget; population_memory_stops; population_partial_fallbacks;
      population_partial_retained; population_resumes; population_retry_certificates; population_saved_bits;
      populations; removed; renew_budget; retained_images; root; seconds; start_population; symmetry_attempts;
      symmetry_expired; symmetry_groups; symmetry_inconclusive; symmetry_members; symmetry_orbits; variables } in
    let by_priority a b=Float.compare (priority b) (priority a) in
    let rec close_population_group members =
      check();
      let size=List.length members in
      if size<3 then members else
      match try_population members with
      | `Applied->[]
      | `Skipped | `Partial->members
      | `Failed when size>=6->
        incr symmetry_splits;
        let half=size/2 in
        let first=close_population_group (List.take half members) in
        first@close_population_group (List.drop half members)
      | `Failed->members in
    let rec population_pass = function
      | []->[]
      | candidate::rest->
        let peers,others=List.partition(same_population candidate)rest in
        let unresolved=close_population_group (candidate::peers) in
        on_auxiliary "population" (details ());
        unresolved@population_pass others in
    let rec apply_candidates candidates =
      match List.stable_sort by_priority candidates with
      | []->()
      | candidate::rest->
        check();process candidate;
        on_auxiliary "applications" (details ());
        apply_candidates rest in
    let proven_candidates=List.rev !candidates in
    (* Recode independent entry sets before giving any closure or population
       the opportunity to consume the shared phase credit. The retained local
       graph is also a complete fallback on the new coordinates. *)
    let try_compact ~before (range,ctx,certificate) =
      check();
      if ctx.independent && Option.is_none(existing_encoding range) &&
        (VarsSet.cardinal ctx.private_support>Z.numbits(Z.of_int(Array.length certificate.patterns-1)) ||
         not(VarsSet.equal ctx.private_support ctx.support)) then begin
        let started=Unix.gettimeofday() in
        let candidate=ref None in
        let finished=compaction_budget(fun ~check->
          let encoding=make_encoding ~check ctx certificate in
          Option.iter(fun encode->
            candidate:=Some(encoding,map_root ~check encode !root))encoding.encode_seed) in
        let elapsed=Unix.gettimeofday()-.started in
        compaction_seconds:= !compaction_seconds+.elapsed;seconds:= !seconds+.elapsed;
        match finished,!candidate with
        | true,Some(encoding,next)->
          root:=next;install_encoding ctx encoding;current_nodes:=None;
          remaining:=List.filter((<>)range)!remaining;
          compact_pending:=(range,ctx,certificate,encoding)::!compact_pending;
          incr compact_pending_count;incr compact_only;
          if before then incr precompacted;
          let gain=float_of_int(VarsSet.cardinal ctx.private_support-List.length encoding.target_vars)
            /.float_of_int(max 1 (List.length model.vars)) in
          renew_budget (`Compaction (gain/.max 0.001 elapsed));
          on_compaction ();
          on_auxiliary "compact" (details ())
        | _->()
      end in
    let savings (_,ctx,certificate)=
      VarsSet.cardinal ctx.private_support-Z.numbits(Z.of_int(Array.length certificate.patterns-1)) in
    List.iter(try_compact ~before:true) (List.stable_sort(fun a b->compare(savings b)(savings a))proven_candidates);
    apply_candidates (population_pass (List.stable_sort by_priority proven_candidates));
    candidates:=[];
    (* Each deferred certificate receives at most one further attempt.
       The budget controller can reserve credit for retries even when the
       first pass has not completed a certificate yet. *)
    Option.iter(fun run->
      let retries=List.rev !deferred in
      let rec retry_candidates candidates =
        match List.stable_sort by_priority candidates with
        | []->()
        | (range,ctx,certificate)::rest->
          check();
          (match apply_certificate ~retry:true run range ctx certificate with
           | `Applied->remaining:=List.filter((<>)range)!remaining
           | `Retained->()
           | `Deferred | `Failed->remaining:=range::!remaining);
          on_auxiliary "retries" (details ());
          retry_candidates rest in
      retry_candidates retries)retry_application_budget;
    deferred:=[];
    (* Reconstruct the binary counter coordinates once, within the reserved
       credit. If this exceeds the budget, retain the last packed checkpoint
       and let ordinary closure handle all components applied after it. *)
    let finish_materialization () =
      let packed=match !root with
      | Packed packed->packed
      | Factored _->
        on_auxiliary "materialize" (details ());
        let started=Unix.gettimeofday() in
        let result=ref None in
        let finished=materialization_budget(fun ~check->result:=Some(materialize ~check !root)) in
          let elapsed=Unix.gettimeofday()-.started in
          materialization_seconds:= !materialization_seconds+.elapsed;
          seconds:= !seconds+.elapsed;
        match finished,!result with
        | true,Some packed->packed
        | _->
          rolled_back:=List.length !factored_ranges;
          let affected= !factored_ranges in
          !rollback();
          remaining:=List.filter(fun range->not(List.exists(fun(r,_,_,_)->r=range)!compact_pending))
            (affected@ !remaining);
          materialize ~check !root in
      rollback:=(fun()->());factored_ranges:=[];
      root:=Packed packed in
    finish_materialization ();
    List.iter(fun((range,_,_) as candidate)->
      if List.mem range !remaining then try_compact ~before:false candidate)proven_candidates;
    (* Compaction is a certificate-backed change of coordinates, independent
       of the shortcut budget. Run the exact local graph on compact codes
       for unfinished components, before ordinary closure of the rest. *)
    let rec close_pending ()=match !compact_pending with
      | []->()
      | (_,ctx,certificate,encoding)::rest->
      check();on_auxiliary "compact_fallback" (details ());
      let started=Unix.gettimeofday() in
      let edges=Array.to_list(Array.mapi(fun code targets->targets,[code])certificate.edges) in
      let groups=compile_groups ~check encoding edges in
      let rec close ()=
        let previous= !root in
        let job=start_job ~check ~factor:true ~counters:ctx.counters
          ~mask:encoding.local_mask ~groups previous in
        job.advance ~check;
        let next=job.partial () in
        root:=next;
        incr compact_fallback_rounds;
        model.metrics.rounds<-model.metrics.rounds+1;
        on_round model.metrics.rounds;
        if not(roots_equal previous next) then close () in
      close();incr compact_fallback_closed;decr compact_pending_count;
      let gain=float_of_int(List.length ctx.events)/.float_of_int(max 1 (Array.length model.explore_events)) in
      on_compact_closure (gain/.max 0.001 (Unix.gettimeofday()-.started));
      compact_pending:=rest;close_pending () in
    compact_pending:=List.rev !compact_pending;
    let close_compacted ()=try close_pending () with Inconclusive->
      (* Restore the original coordinates if a local graph cannot be used
         on the current symbolic root. All committed partial images remain
         reachable and the ordinary closure handles the unresolved ranges. *)
      let packed=materialize ~check !root in
      let labelled=expand_populations ~check !populations packed in
      root:=Packed(List.fold_left(fun root decode->decode root)labelled !restore);
      variables:=active;restore:=[];translate:=[];populations:=[];decoding_supports:=[];removed:=0;
      remaining:=List.map(fun(range,_,_,_)->range)!compact_pending@ !remaining;
      compact_pending:=[];compact_pending_count:=0 in
    close_compacted ();
    (* A successful fallback closure is useful progress in its own right.
       Spend the renewed credit on still-unapplied certificates before
       giving the entire remaining problem to ordinary exploration. *)
    if !compact_fallback_closed>0 && !remaining<>[] then begin
      root:=Packed(materialize ~check !root);
      let retry=Option.value ~default:application_budget retry_application_budget in
      let candidates=List.filter(fun(range,_,_)->List.mem range !remaining)proven_candidates in
      List.iter(fun(range,ctx,certificate)->
        check();
        let before= !application_attempts in
        let result=apply_certificate ~revalidate:true ~retry:true retry range ctx certificate in
        post_compact_attempts:= !post_compact_attempts+(!application_attempts-before);
        (match result with
        | `Applied->remaining:=List.filter((<>)range)!remaining
        | `Retained->
          if Option.is_some(existing_encoding range) then remaining:=List.filter((<>)range)!remaining
        | `Deferred | `Failed->());
        on_auxiliary "retries" (details ())) (List.stable_sort by_priority candidates);
      finish_materialization ();
      compact_pending:=List.rev !compact_pending;
      close_compacted ()
    end;
    let packed=materialize ~check !root in
    root:=Packed packed;
    let expand root=List.fold_left(fun root decode->decode root)(expand_populations ~check !populations root)!restore in
    let encode predicate=List.fold_right(fun encode root->encode root)!translate predicate in
    let result root variables expand encode blocks =
      let expanded=lazy(expand root) in
      if Array.exists(fun event->not(equals event.overflow f))model.explore_events then
        check_overflow ~check ~intersects model (Lazy.force expanded);
      let fields=details ()@["phase_compact_variables",`Int(List.length variables)] in
      on_auxiliary "complete" fields;
      let vars=VarsSet.from_list variables in
      (* Expand only the distinguished members read by a labelled predicate.
         The remaining histogram stands for all permutations of the other
         members, so its multinomial weight uses the reduced population size. *)
      let distinguished_cache=Hashtbl.create 8 in
      let distinguish needed =
        let selection=List.map(fun block->List.map needed block.population_members)blocks in
        match Hashtbl.find_opt distinguished_cache selection with
        | Some result->result
        | None->
          let result=List.fold_left2(fun (root,vars,remaining) block flags->
            let selected,kept=List.combine flags block.population_members |> List.partition fst in
            let root,vars=List.fold_left(fun(root,vars) (_,member)->
              check();expand_member ~check block member root,VarsSet.union vars member.member_encoded)
              (root,vars)selected in
            if kept=[] then
              remove_variables block.histogram_mask root,VarsSet.diff vars block.histogram_mask,remaining
            else root,vars,{block with population_members=List.map snd kept}::remaining)
            (root,vars,[])blocks selection in
          (* Many original transition guards distinguish the same process.
             Reuse its expansion without retaining an unbounded collection
             of labelled roots. *)
          if Hashtbl.length distinguished_cache>=16 then Hashtbl.clear distinguished_cache;
          Hashtbl.add distinguished_cache selection result;result in
      let condition predicate =
        let predicate=encode predicate in
        let root,vars,remaining=distinguish(fun member->
          not(equals predicate (remove_variables member.member_encoded predicate))) in
        root,vars,remaining,predicate in
      let count_states ()=weighted_count ~check blocks vars root in
      let count_where predicate =
        let root,vars,blocks,predicate=condition predicate in
        weighted_count ~check blocks vars (root &&& predicate) in
      let intersects_where predicate =
        let root,_,_,predicate=condition predicate in intersects root predicate in
      let transfer_quotient ~reads ~writes apply =
        let needed member=not(VarsSet.disjoint member.member_original writes) ||
          List.exists(fun predicate->
            not(equals predicate (remove_variables member.member_original predicate)))reads in
        if blocks=[] || List.for_all(fun block->List.for_all needed block.population_members)blocks then None
        else begin
          let root,_,remaining=distinguish needed in
          let retained=List.fold_left(fun support block->List.fold_left(fun support member->
            VarsSet.union support member.member_original)support block.population_members)VarsSet.empty remaining in
          let later,now=List.partition(fun(mask,_)->not(VarsSet.disjoint mask retained)) !decoding_supports in
          let decode root steps=List.fold_left(fun root (_,decode)->decode root)root steps in
          let quotient_root=apply (decode root now) in
          let quotient_key=List.map(fun block->block.population_id::
            List.map(fun member->VarsSet.min_elt member.member_original)block.population_members)remaining in
          Some {quotient_root;quotient_key;
            expand_quotient=(fun root->decode (expand_populations ~check remaining root)later)}
        end in
      {compact_root=root;compact_vars=variables;restore=(fun()->Lazy.force expanded);
        translate=encode;count_states;count_where;intersects_where;transfer_quotient;auxiliary_details=fields} in
    match !remaining with
    | [] when Option.is_some model.phase_components->
      result packed (VarsSet.elements !variables) expand encode !populations
    | _->
      let ranges=List.sort_uniq compare !remaining |> List.concat_map(fun range->
        Option.value ~default:[range] (Hashtbl.find_opt fallback_ranges range)) |> List.sort_uniq compare in
      let groups=List.map(fun(first,past)->Array.sub model.event_groups first (past-first))ranges in
      let offset=ref 0 in
      let ranges=List.map(fun groups->let first= !offset in offset:=first+Array.length groups;first,!offset)groups in
      let events=Array.concat groups |> Array.to_list |> List.concat_map Array.to_list
        |> List.concat_map(fun event->event.provenance)
        |> List.sort_uniq String.compare |> List.map(Hashtbl.find by_id) |> Array.of_list in
      (* A bound witness needs the original fields. When remaining firings
         have no overflow predicates they can close directly on the compact
         root, since their supports exclude every re-encoded field. *)
      let keep_compact=Option.is_some model.phase_components &&
        Array.for_all(fun event->equals event.overflow f)events in
      let seed,vars,expand,encode=if keep_compact then packed,VarsSet.elements !variables,expand,encode
        else expand packed,model.vars,Fun.id,Fun.id in
      let pending=match model.phase_components with None->model | Some _->
        {model with initial=seed;vars;phase_components=Some ranges;event_groups=Array.concat groups;
          explore_events=events} in
      on_auxiliary "fallback" (details ()@["phase_compact_variables",`Int(List.length vars)]);
      let reached=explore ~check ~intersects ~on_round pending in
      result reached vars expand encode (if keep_compact then !populations else [])

end
