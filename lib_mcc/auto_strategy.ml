(* Use encoded fields as vertices. An affine guard also reads the stored
   inputs of its reconstruction, including when testing token overflow. *)
let component_block_size ~check net (reduction:Reduction.t) (layout:Layout.t) =
  let vertices=Array.length (Reduction.groups reduction) in
  if vertices<2 || Array.length net.Petri.transitions<16 then None else
  let fields=Layout.groups_by_place (Array.length net.places) (Reduction.groups reduction) in
  let support=Array.map(fun gi->if gi<0 || Z.sign layout.widths.(gi)=0 then [] else [gi])fields in
  List.iter(fun (place,(expression:Petri_reduction.Equations.affine))->
    support.(place)<-List.concat_map(fun (stored,_)->support.(stored))expression.terms
  )(Reduction.equations reduction);
  let dependency=Dependency.make ~net ~place_support:support ~place_variables:support () in
  let supports=Array.mapi(fun t (_tr:Petri.transition)->
    check();
    if (Reduction.disabled_transitions reduction).(t) || (Reduction.transition_representative reduction).(t)<>t then []
    else (Dependency.transition dependency t).support
  )net.transitions in
  let labels=Event_components.labels ~check ~vertices supports in
  let sizes=Array.make vertices 0 in
  let total=ref 0 and largest=ref 0 in
  Array.iter(fun label->if label>=0 then begin
    incr total;
    sizes.(label)<-sizes.(label)+1;
    largest:=max !largest sizes.(label)
  end)labels;
  (* Leave tiny and heavily coupled cases on the existing profiles.
     Use the largest component's original event count as the chunk limit. *)
  if !total>=16 && !largest<= !total - (!total+3)/4 then Some !largest else None

(* A connected event graph can still have useful locality: transitions whose
   highest encoded bit falls in the same band form a smaller closure step.
   Estimate the work from the union of the encoded fields touched by each band.
   This is deliberately conservative; block closure repeats bands to a global
   fixpoint, so a modest estimated saving is not enough to switch strategies. *)
let support_band_block_size ~check net config (reduction:Reduction.t) (layout:Layout.t) =
  let transitions=Array.length net.Petri.transitions in
  let groups=Reduction.groups reduction in
  if transitions<16 || config.Config.group<1 || Array.length groups<2 then None else
  let fields=Layout.groups_by_place (Array.length net.places) groups in
  let place_support=Array.map(fun gi->if gi<0 || Z.sign layout.widths.(gi)=0 then [] else [gi])fields in
  List.iter(fun (place,(expression:Petri_reduction.Equations.affine))->
    place_support.(place)<-List.concat_map(fun (stored,_)->place_support.(stored))expression.terms
  )(Reduction.equations reduction);
  let dependency=Dependency.make ~net ~place_support ~place_variables:place_support () in
  let interleaved=match layout.positions with
    | Some _ as positions->positions
    | None when config.Config.order="bit-interleaved"->Some(Layout.bit_order layout)
    | None->None in
  let frame=Layout.frame ?interleaved layout ~changed:[] in
  let total=ref Z.zero in
  Array.iter(fun width->total:=Z.add !total width)layout.widths;
  if Z.equal !total Z.zero then None else
  let bands=Hashtbl.create 16 in
  Array.iteri(fun ti (_tr:Petri.transition)->
    check();
    if not (Reduction.disabled_transitions reduction).(ti)
       && (Reduction.transition_representative reduction).(ti)=ti then begin
      let support=(Dependency.transition dependency ti).support |> List.sort_uniq Int.compare in
      if support<>[] then begin
        let last=List.fold_left(fun bit group->
          if group<0 || group>=Array.length groups then bit
          else Array.fold_left(fun high variable->Z.max high (Z.of_int variable)) bit frame.Layout.source.(group)) Z.zero support in
        let band=Z.div last (Z.of_int config.group) in
        let scope=List.fold_left(fun bits group->
          if group<0 || group>=Array.length groups then bits
          else Z.add bits layout.widths.(group)) Z.zero support in
        let count,scope_max=Option.value ~default:(0,Z.zero)(Hashtbl.find_opt bands band) in
        Hashtbl.replace bands band (count+1,Z.max scope_max scope)
      end
    end)net.transitions;
  let total_events=Hashtbl.fold(fun _ (count,_) n->n+count)bands 0 in
  let largest=Hashtbl.fold(fun _ (count,_) n->max n count)bands 0 in
  let local_work=Hashtbl.fold(fun _ (count,scope) work->
    Z.add work (Z.mul (Z.of_int count) (Z.mul scope scope))) bands Z.zero in
  let global_work=Z.mul (Z.of_int total_events) (Z.mul !total !total) in
  (* At least three non-dominant bands and a 4x predicted reduction are
     required. The latter leaves headroom for fixpoint-round overhead. *)
  if Hashtbl.length bands>=3 && total_events>=16 && largest*4<=total_events*3
     && Z.mul local_work (Z.of_int 4)<=global_work
  then Some (Hashtbl.length bands) else None

(* A guard on a reconstructed place can read the code of many exclusive
   groups. Interleaving their bits makes the ROBDD track partial codes for
   several groups at once. Keep each code contiguous in that case, using
   the group order already selected from transition interactions. *)
let keep_exclusive_codes_together ~check net reduction (layout:Layout.t) =
  let groups=Reduction.groups reduction in
  let fields=Layout.groups_by_place (Array.length net.Petri.places) groups in
  let thresholds=Reduction.guard_thresholds net reduction in
  let wide_guard=List.exists(fun (place,(equation:Petri_reduction.Equations.affine))->
    check();
    thresholds.(place)<>[] &&
    (List.filter_map(fun (stored,_)->
      let gi=fields.(stored) in
      if gi>=0 && groups.(gi).kind=Reduction.Exclusive && Z.gt layout.widths.(gi) Z.one
      then Some gi else None)equation.terms
     |> List.sort_uniq Int.compare |> List.length)>=4
  )(Reduction.equations reduction) in
  if wide_guard && layout.compact && Z.leq layout.required Config.symbolic_variable_limit then
    Some {layout with positions=Some(Layout.contiguous_positions layout)}
  else None

(* Profiles with measured results, before testing any symmetry-guided order. *)
let prepare ~check ?progress ?floor_bounds ?certified_bounds ?certified_sums ?pending_properties
    ?comparison_supports net config =
  (* Chunked union relations amortize images across a full examination.
     With few pending properties, local updates avoid constructing those
     unions before a targeted backward search can use individual guards. *)
  let few_pending=Option.fold ~none:false ~some:(fun count->count<=4) pending_properties in
  let factor_transition_relations =
    config.Config.exam="ReachabilityFireability" && Array.length net.Petri.transitions>100
    && not few_pending in
  let state_strategy=config.exam="StateSpace" &&
    List.mem config.strategy ["block-closure";"block-delta";"hierarchical-closure"] in
  let ltl=List.mem config.exam ["LTLCardinality";"LTLFireability"] in
  let configured_order=(config.exam="StateSpace" || ltl) && config.order<>Config.defaults.order in
  let same_write=config.exam="StateSpace" && Config.compact_same_write config in
  let binary={config with Config.auto_strat=false; seed_repeated_bounds=Some false;
    encoding="binary"; order=(if configured_order then config.order else "transition-interleaved");
    relation=(if same_write then config.relation else if factor_transition_relations then "partitioned" else "local");
    representation="auto"; reduction="structural";
    strategy=(if state_strategy then config.strategy else "bfs-frontier");
    temporaries=(if factor_transition_relations then "auto" else "shared")} in
  let nupn=
    if config.exam<>"StateSpace" || configured_order || state_strategy || same_write ||
       Option.is_some floor_bounds || not(Z.equal config.bound Z.one)
    then None
    else
      let profile={binary with encoding="nupn"; order="transition-interleaved"; relation="groups-fixed-mask";
        relation_group_divisor=4; temporaries="auto"} in
      try
        let plan=Symbolic.prepare ~check ?progress net profile in
        if not(Config.fits Config.C68mt (Symbolic.required_variables plan)) then None else
        let transitions=Array.length net.Petri.transitions in
        let groups=match plan with
          | Symbolic.Legacy layout->List.length(Symbolic.legacy_groups layout)
          | Symbolic.Reduced _->assert false in
        if transitions>=4096 && transitions/max 1 groups>=32 then
          Some({profile with relation="partitioned"},plan,"certified_nupn_partitioned")
        else Some(profile,plan,"certified_nupn")
      with Status.Error(Status.Unsupported,_) -> None in
  match nupn with
  | Some choice->choice
  | None->
    let adaptive=Option.is_some floor_bounds in
    let binary=if adaptive && not state_strategy then {binary with strategy="chaining";temporaries="auto"} else binary in
    let probe=config.bounds="certified" && config.seed_repeated_bounds<>Some false in
    let binary={binary with seed_repeated_bounds=Some probe} in
    let plan=Symbolic.prepare ~check ?progress ~prefer_local_guards:true
      ~marking_certificates:true ?floor_bounds ?certified_bounds ?certified_sums ?comparison_supports net binary in
    let binary,plan,capacity_fallback=match plan with
      | Symbolic.Reduced(reduction,layout,timings)
        when factor_transition_relations && Z.gt layout.required Config.symbolic_variable_limit
             && Z.leq layout.state Config.symbolic_variable_limit->
        Option.iter(fun emit->emit "local_layout_capacity_probe")progress;
        let started=Unix.gettimeofday() in
        let local={binary with relation="local";temporaries="shared"} in
        let candidate=Layout.make ~check net local reduction in
        if Z.lt candidate.required layout.required then
          let candidate={candidate with ordering=layout.ordering} in
          local,Symbolic.Reduced(reduction,candidate,
            ("local_layout_capacity_probe",Unix.gettimeofday()-.started)::timings),true
        else binary,plan,false
      | _->binary,plan,false in
    let factor_transition_relations=binary.relation="partitioned" in
    (* The reduction already has the certified limits and any floors supplied
       by a retry. Report activation only if the probe grew a useful floor. *)
    let raised=match plan with
      | Symbolic.Reduced(reduction,_,_)->Array.exists Fun.id (Reduction.repeated_firing_floor reduction)
      | Symbolic.Legacy _->false in
    let enabled=probe && (raised || config.seed_repeated_bounds=Some true) in
    let binary={binary with seed_repeated_bounds=Some enabled} in
    let expensive_guard=match plan with
      | Symbolic.Legacy _->false
      | Symbolic.Reduced(reduction,_,_)->
        if (Reduction.equations reduction)=[] then false else
        let thresholds=Reduction.guard_thresholds net reduction in
        let estimate=Reduction.guard_estimator ~check ~thresholds net binary reduction in
        List.exists(fun (place,(equation:Petri_reduction.Equations.affine))->
          match equation.terms with
          | _::_::_ ->fst(estimate place equation)>=Reduction.guard_work_limit
          | _->false)(Reduction.equations reduction) in
    let plan,grouped_codes=match plan with
      | Symbolic.Reduced(reduction,layout,timings)->
        (match keep_exclusive_codes_together ~check net reduction layout with
         | Some layout->Symbolic.Reduced(reduction,layout,timings),true
         | None->plan,false)
      | Symbolic.Legacy _->plan,false in
    (* The relaxed LTL universe contains only valid control codes and
       certified phase restrictions. Interleaving is useful for arithmetic
       in this case. A strict universe must instead join all counter bounds,
       which can have exponentially many independent residuals. *)
    let plan,domain_order=match plan with
      | Symbolic.Reduced(reduction,layout,timings)
        when ltl && not configured_order && Option.is_none layout.positions &&
             Z.leq layout.required Config.symbolic_variable_limit ->
        let relaxed=config.bounds="certified" && not config.diagnostics &&
          Array.for_all2 (||) (Reduction.certified reduction) (Reduction.invariant_bounds reduction) &&
          (Option.is_some(Phase_domain.detect ~check net reduction) ||
           List.exists(fun (_,eq)->Reduction.dense_domain_equation eq)(Reduction.equations reduction)) in
        let interleaved=Layout.bound_domain_nodes reduction layout (Layout.bit_order layout) in
        if not relaxed && Z.gt interleaved (Z.of_int 1_000_000) then
          let contiguous=Layout.contiguous_positions layout in
          Symbolic.Reduced(reduction,{layout with positions=Some contiguous},timings),true
        else plan,false
      | _->plan,false in
    let profile=binary in
    let reason=if capacity_fallback then "local_updates_for_capacity"
      else if factor_transition_relations then
        if expensive_guard then "transition_relation_factorization_and_affine_guard"
        else "transition_relation_factorization"
      else if domain_order then "contiguous_fields_for_strict_domain"
      else if grouped_codes then "contiguous_exclusive_codes_for_affine_guards"
      else if few_pending && config.exam="ReachabilityFireability" then
        "local_updates_for_remaining_fireability"
      else match adaptive,expensive_guard with
      | true,true->"adaptive_bounds_affine_guard_and_transition_interactions"
      | true,false->"adaptive_bounds_and_transition_interactions"
      | false,true->"affine_guard_and_transition_interactions"
      | false,false->"binary_transition_interactions" in
    let block_size=match plan with
      | Symbolic.Legacy _->None
      | Symbolic.Reduced(reduction,layout,_)->component_block_size ~check net reduction layout in
    let support_bands=if factor_transition_relations then None else match plan with
      | Symbolic.Legacy _->None
      | Symbolic.Reduced(reduction,layout,_)->support_band_block_size ~check net profile reduction layout in
    if state_strategy then {profile with event_groups=config.event_groups},plan,"configured_state_space_strategy"
    else match ((if factor_transition_relations then None else block_size),support_bands) with
    | None,None->profile,plan,reason
    | Some group,_->
      {profile with strategy="block-closure";
        event_groups=(if config.fixed_event_groups then config.event_groups else "component");
        group=(if config.fixed_event_groups then config.group else group)},
      plan,"independent_components"
    | None,Some bands->
      {profile with strategy=(if same_write then "block-closure" else "block-delta");
        event_groups=(if config.fixed_event_groups then config.event_groups else "support")},
      plan,Printf.sprintf "%ssupport_locality_%d_bands" (if domain_order then "contiguous_fields_for_strict_domain_" else "") bands

let bit_order_probe_eligible ~auto_strategy_requested ~native (config:Config.t)
    ~transition_count ~required_variables =
  auto_strategy_requested && native && config.encoding="binary"
  && config.order="transition-interleaved"
  && transition_count>=8 && transition_count<=512
  && Z.leq required_variables (Z.of_int 512)

type bit_order_probe_result={
  completed_transitions:int;
  all_transitions_completed:bool;
  budget_exhausted:bool;
  total_native_nodes:int option;
  initial_state_nodes:int option;
}

type bit_order_choice=Transition_interleaved | Transition_contiguous

let select_bit_order ~interleaved ~contiguous =
  if interleaved.completed_transitions<>contiguous.completed_transitions then
    (if contiguous.completed_transitions>interleaved.completed_transitions
     then Transition_contiguous,"more_transitions_compiled"
     else Transition_interleaved,"more_transitions_compiled")
  else if interleaved.budget_exhausted<>contiguous.budget_exhausted then
    (if contiguous.budget_exhausted then Transition_interleaved,"budget_not_exhausted"
     else Transition_contiguous,"budget_not_exhausted")
  else if interleaved.budget_exhausted || contiguous.budget_exhausted then
    Transition_interleaved,"equal_partial_progress_keep_interleaved"
  else if not interleaved.all_transitions_completed || not contiguous.all_transitions_completed then
    Transition_interleaved,"incomplete_without_budget_signal_keep_interleaved"
  else match interleaved.total_native_nodes,contiguous.total_native_nodes with
  | Some left,Some right when left<>right->
    (if right<left then Transition_contiguous,"lower_total_native_nodes"
     else Transition_interleaved,"lower_total_native_nodes")
  | _->match interleaved.initial_state_nodes,contiguous.initial_state_nodes with
    | Some left,Some right when left<>right->
      (if right<left then Transition_contiguous,"lower_initial_state_nodes"
       else Transition_interleaved,"lower_initial_state_nodes")
    | _->Transition_interleaved,"equal_nodes_keep_interleaved"

let probe_bit_order ~check net profile plan =
  ignore check;
  match plan with
  | Symbolic.Reduced(_,layout,_)
    when profile.Config.encoding="binary" && profile.order="transition-interleaved"
      && Array.length net.Petri.transitions>=8 && Array.length net.transitions<=512
      && Z.leq layout.required (Z.of_int 512) ->
    (* Defer the option-faithful sample compilation until Solver_symbolic has
       the exact constraints and helper functions used by the real solve. *)
    let count=Array.length net.Petri.transitions in
    Progress.write "bit-order-comparison.json" (`Assoc[
      "status",`String "scheduled";
      "candidate_transitions",`Int count;
      "sampling_order",`String "low_cost_round_robin_across_four_transition_bands";
      "order_budget_seconds",`Int 20;"transition_budget_seconds",`Int 5;
      "transition_count",`Int count;
      "selected_order",`String profile.order]);
    profile,plan,"transition_order_ab_deferred_to_full_preparation"
  | _->profile,plan,""

(* A common order is preferable while it is competitive for each formula.
   For a small number of remaining LTL queries, compare that order with
   the order selected for each query alone before allocating any ROBDDs. *)
let ltl_context_groups ~check ~certified_bounds net (config:Config.t) queries =
  let shared reason=[queries],`Assoc["reason",`String reason] in
  if List.length queries<2 || List.length queries>8 || not config.auto_strat ||
     config.order<>Config.defaults.order || config.comparison_order<>"auto" ||
     config.timeout<2. || Array.length net.Petri.places>4096 ||
     Array.length net.transitions>4096
  then shared "shared_context"
  else begin
    let exception Budget in
    let until=Unix.gettimeofday()+.min 2. (config.timeout*.0.02) in
    let check_probe ()=check();if Unix.gettimeofday()>=until then raise Budget in
    let comparisons queries reduction=Property.ordering_comparisons ~check:check_probe net
      (List.map(fun (p:Property.t)->p.formula)queries)reduction in
    try
      let _,plan,_=prepare ~check:check_probe ~certified_bounds
        ~pending_properties:(List.length queries) ~comparison_supports:(comparisons queries) net config in
      match plan with
      | Symbolic.Legacy _->shared "legacy_layout"
      | Symbolic.Reduced(reduction,layout,_)->
        let groups=Array.map(fun (g:Reduction.group)->g.places)(Reduction.groups reduction) in
        let support=Symbolic_layout.ordering_place_support ~reduction (Array.length net.places) groups in
        let shared_order=Array.init(Array.length groups)Fun.id in
        let candidates=List.map(fun (p:Property.t)->
          check_probe();
          let comparisons=comparisons [p] reduction in
          let edges=List.filter_map(fun(places,_)->
            let fields=List.concat_map(Array.get support)places |>List.sort_uniq Int.compare in
            match fields with _::_::_ when List.length fields<=64->Some fields | _->None)comparisons in
          let shared_cost=Transition_order.span ~check:check_probe (Array.length groups) edges shared_order in
          let order,report=Symbolic_layout.transition_permutation ~check:check_probe ~reduction
            ~comparisons ~comparison_order:config.comparison_order net groups in
          let individual_cost=report.comparison_span_after in
          let specific=shared_cost-individual_cost>=8 && individual_cost<=shared_cost/2 in
          (if specific then order else shared_order),p,
          `Assoc["id",`String p.id;"shared_comparison_span",`Int shared_cost;
            "individual_comparison_span",`Int individual_cost;"specific_order",`Bool specific]
        )queries in
        let rec group = function
          | []->[]
          | (order,p,_)::rest->
            let same,others=List.partition(fun(peer,_,_)->peer=order)rest in
            (p::List.map(fun(_,p,_)->p)same)::group others in
        let groups=group candidates in
        groups,`Assoc["reason",`String(if List.length groups>1 then "comparison_specific_orders" else "shared_order");
          "shared_variables",`String(Z.to_string layout.required);
          "queries",`List(List.map(fun(_,_,details)->details)candidates)]
    with
    | Budget->shared "order_probe_budget"
    | Status.Error((Status.Unsupported | Status.Variable_limit),_)->shared "order_probe_unavailable"
  end

let describe ?(details=[]) profile plan reason =
  let required=Symbolic.required_variables plan in
  let backend=Config.backend required in
  let workload_class=match profile.Config.exam with
    | "StateSpace"->"symbolic_state_enumeration"
    | "UpperBounds"->"symbolic_bound_reachability"
    | "LTLCardinality" | "LTLFireability"->"ltl_temporal_product"
    | "CTLCardinality" | "CTLFireability"->"ctl_fixed_points"
    | _->"reachability_property" in
  `Assoc(details @ ["workload_class",`String workload_class;
    "reason",`String reason;"options",Config.to_json profile;
    "variables",`Int(Z.to_int required);
    "implementation",`String(Config.backend_name backend)])

type symmetry = {
  families : Symmetry.family list;
  before : Z.t;
  after : Z.t;
  chosen_order : string;
  order_reason : string;
  aggregate_reason : string;
  detection_method : string;
  detection_status : string;
  baseline_measurement : Symmetry_order.measurement option;
  candidate_measurement : Symmetry_order.measurement option;
}

type selection =
  | Symbolic_plan of Config.t * Symbolic.plan * string
  | Symmetric_plan of Config.t * Symbolic.plan * string * Petri.t * symmetry * Population.t option
  | Combinatorial of Config.t * Paired_transfer_ring.t
  | Marked_graph of Config.t * Marked_graph_liveness.t

let fireability_atoms formula =
  let rec collect acc = function
    | Property.Fireable ids->ids::acc
    | Property.Neg f | Property.EX f | Property.AX f | Property.EF f
    | Property.AF f | Property.EG f | Property.AG f->collect acc f
    | Property.And fs | Property.Or fs->List.fold_left collect acc fs
    | Property.EU(a,b) | Property.AU(a,b)->collect (collect acc a) b
    | _->acc in
  collect [] formula

(* Small fireability sets often name individual unfolded processes, which
   prevents quotienting the whole color class. Pin just those processes and
   retain the symmetric population of all remaining members. Property.map
   below remains the final, exact check for every candidate quotient. *)
let pin_property_members ~check (net:Petri.t) properties candidates =
  let exception Pin_budget in
  let selected=ref [] and selected_count=ref 0 in
  (try List.iter(fun (p:Property.t)->
    List.iter(fun ids->if List.length ids<=1000 then List.iter(fun id->
      check();
      if !selected_count>=4096 then raise Pin_budget;
      incr selected_count;selected:=id::!selected)ids)(fireability_atoms p.formula))properties
   with Pin_budget->());
  if !selected_count>=4096 then candidates else
  let selected=List.rev !selected in
  let selected_ids=Hashtbl.create(max 16(List.length selected)) in
  List.iter(fun id->Hashtbl.replace selected_ids id ())selected;
  let transition_index=Hashtbl.create(max 16(List.length selected)) in
  Array.iteri(fun i (tr:Petri.transition)->
    check();if Hashtbl.mem selected_ids tr.id then Hashtbl.replace transition_index tr.id i)net.transitions;
  List.map(fun (members:int array array)->
    let owner=Hashtbl.create (Array.length net.places) in
    Array.iteri(fun member places->Array.iter(fun place->Hashtbl.replace owner place member)places)members;
    let pinned=Array.make(Array.length members)false in
    List.iter(fun id->
      check();
      match Hashtbl.find_opt transition_index id with
      | None->()
      | Some index->List.iter(fun place->Option.iter(fun member->pinned.(member)<-true)
          (Hashtbl.find_opt owner place))(Petri.Arcs.touched net.transitions.(index)))selected;
    Array.of_list(Array.to_list(Array.mapi(fun i member->i,member)members)
      |> List.filter_map(fun(i,member)->if pinned.(i) then None else Some member)))candidates
  |> List.filter(fun members->Array.length members>1)

let symmetry_plan ~check ?progress ?floor_bounds ?(certified_bounds=[]) ?properties ?generic_formula
    ?colored_model_path ~allow_population net config profile plan reason =
  let before=Symbolic.required_variables plan in
  let exceeds_limit=not(Config.fits Config.C68mt before) in
  let report={families=[];before;after=before;chosen_order=profile.Config.order;
    order_reason="no_proven_symmetry";aggregate_reason="within_native_capacity";
    detection_method="not_run";detection_status="not_run";
    baseline_measurement=None;candidate_measurement=None} in
  Option.iter(fun emit->emit "symmetry_detection")progress;
  let fireability_population =
    generic_formula=None && Option.is_some properties &&
    List.mem config.Config.exam ["ReachabilityFireability";"CTLFireability"] in
  let ltl_fireability_population =
    generic_formula=None && Option.is_some properties && config.Config.exam="LTLFireability" in
  let observations=
    try Some(if fireability_population then Array.make (Array.length net.Petri.places) false
      else Property.observed_places ~check ?properties ?generic_formula net config.Config.exam)
    with Status.Error((Status.Unsupported | Status.Invalid_input),_) | Sys_error _ -> None in
  let deadline=Unix.gettimeofday()+.(if fireability_population then 30. else 0.5) in
  let exception Detection_limit in
  let color_detection_limited=ref false in
  let memory_limit=min (Config.memory_bytes config.Config.memory/8) (512*1024*1024) in
  let next_memory_check=ref 0. in
  let check_detection ()=
    check();
    let now=Unix.gettimeofday() in
    if now>deadline then raise Detection_limit;
    if now>= !next_memory_check then begin
      next_memory_check:=now+.0.1;
      let heap=(Gc.quick_stat()).heap_words*(Sys.word_size/8) in
      if heap>memory_limit then begin
        Gc.full_major();
        if (Gc.stat()).live_words*(Sys.word_size/8)>memory_limit then raise Detection_limit
      end
    end in
  let color_candidates = match fireability_population,colored_model_path with
    | true,Some path ->
      let source_too_large=try
        (Unix.stat path).Unix.st_size > min (memory_limit/4) (64*1024*1024)
        with Sys_error _->false in
      if source_too_large then (color_detection_limited:=true;[]) else
      (try
         let candidates=Colored_slots.population_candidates ~check:check_detection net path in
         let formulas=match properties with
           | Some property_path->Property.load property_path
           | None->[] in
         pin_property_members ~check:check_detection net formulas candidates
         |> List.map(fun members->{Symmetry.members;local=true})
         |> Symmetry.verify_population_families ~check:check_detection net
       with Detection_limit -> color_detection_limited:=true;[]
          | Out_of_memory ->color_detection_limited:=true;Gc.full_major();[]
          | Status.Error _ | Sys_error _ -> [])
    | _ -> [] in
  let ltl_transition_labels=ref None in
  let families,detection_failure=match observations with
    | None->[],Some "property_observations_unavailable"
    | Some _ when fireability_population && Option.is_some colored_model_path ->
      color_candidates,(if !color_detection_limited then Some "detection_budget" else None)
    | Some observed->
      try
        let incidences=Array.fold_left(fun total (tr:Petri.transition)->
          check_detection();total+List.length tr.Petri.pre+List.length tr.post)0 net.transitions in
        (* The refinement graph stores several OCaml objects per incidence and
           can dwarf an unfolded model. Symmetry is optional, so cap this
           search before constructing the graph. *)
        if incidences>250_000 || Array.length net.transitions>250_000 then raise Detection_limit;
        let transition_labels=if not ltl_fireability_population then None else
          Option.bind properties (fun path->
            try
              let root=Xml.load path in
              let atoms=ref [] in
              let rec visit node=
                check_detection();
                if Xml.tag node="is-fireable" then begin
                  let ids=Xml.elements node |> List.map(fun child->
                    if Xml.tag child<>"transition" then raise Exit;
                    Xml.text child) |> List.sort_uniq String.compare in
                  if ids<>[] && not(List.mem ids !atoms) then atoms:=ids::!atoms
                end else List.iter visit (Xml.elements node) in
              visit root;
              let atom_index=List.mapi(fun i ids->ids,i)!atoms in
              let wanted=Hashtbl.create 128 in
              List.iter(fun (atom,_)->List.iter(fun id->Hashtbl.replace wanted id ())atom)atom_index;
              let ids=Hashtbl.create(Hashtbl.length wanted) in
              Array.iteri(fun i (tr:Petri.transition)->
                check_detection();if Hashtbl.mem wanted tr.id then Hashtbl.add ids tr.id i)net.transitions;
              let memberships=Array.make(Array.length net.transitions)[] in
              List.iter(fun (atom,i)->List.iter(fun id->Option.iter(fun t->
                memberships.(t)<-i::memberships.(t))(Hashtbl.find_opt ids id))atom)atom_index;
              Some(Array.map(fun labels->String.concat "," (List.map string_of_int(List.sort Int.compare labels)))memberships)
            with Detection_limit->raise Detection_limit | _->None) in
        ltl_transition_labels:=transition_labels;
        let detect=if fireability_population then Symmetry.detect_coupled else Symmetry.detect in
        detect ~check:check_detection ?transition_labels ~observed net,None
      with Detection_limit -> [],Some "detection_budget" in
  let detection_method=if fireability_population then
      if Option.is_some colored_model_path then "colored_population_projection"
      else "coupled_petri_automorphisms"
    else "observed_petri_automorphisms" in
  let detection_status=match detection_failure,families with
    | Some failure,_->failure
    | None,[]->"no_certified_families"
    | None,_->"certified_families_found" in
  let report={report with families;detection_method;detection_status} in
  let aggregate =
    match exceeds_limit,detection_failure with
    | false,_->Error "within_native_capacity"
    | true,Some failure->Error failure
    | true,None when families=[]->Error "no_proven_symmetry"
    | true,None->
    if Option.is_some generic_formula ||
      not(List.mem config.exam ["StateSpace";"ReachabilityDeadlock";"OneSafe"] ||
          fireability_population || ltl_fireability_population) then
      Error "unsupported_exam"
    else if not allow_population then Error "population_bounds_overflow"
    else if Option.is_some floor_bounds || config.bounds<>"certified" then Error "incompatible_bounds"
    else
      let candidate_sets =
        let disjoint chosen family=
          List.for_all(fun existing->
            let places=Hashtbl.create 32 in
            Array.iter(Array.iter(fun p->Hashtbl.replace places p ()))existing.Symmetry.members;
            Array.for_all(fun member->Array.for_all(fun p->not(Hashtbl.mem places p))member)family.Symmetry.members)chosen in
        let maximal=List.fold_left(fun chosen family->if disjoint chosen family then family::chosen else chosen)[]families in
        maximal::List.map(fun family->[family])families
        |> List.filter(fun set->set<>[])
        |> List.sort_uniq(fun a b->
          let by_size=Int.compare (List.length b) (List.length a) in
          if by_size<>0 then by_size else Stdlib.compare a b) in
      let population_candidates=ref 0 and property_preserving_candidates=ref 0 in
      let eligible = List.filter_map(fun family_set->
        match Population.build ~check ?transition_labels:!ltl_transition_labels net family_set with
        | None->None
        | Some quotient->
        incr population_candidates;
        let property_invariant =
          if ltl_fireability_population then
            (match properties with Some path->Population.ltl_properties_preserved quotient path|None->false)
          else if not fireability_population then true else
          match properties with
          | None->false
          | Some path->
            try Option.is_some(Population.map_properties quotient (Property.load path))
            with Status.Error _ | Sys_error _->false in
        if property_invariant then (incr property_preserving_candidates;Some quotient) else None) candidate_sets in
      (match eligible with
       | []->Error (if !population_candidates=0 then "no_supported_local_population"
         else if !property_preserving_candidates=0 then "symmetry_changes_ltl_labels"
         else "no_property_preserving_population")
       | quotients->
         Option.iter(fun emit->emit "population_layout")progress;
         let choices=List.filter_map(fun quotient->
           try
             let quotient_plan=Symbolic.prepare ~check ?progress ~marking_certificates:true
               ~certified_bounds:(Population.map_bounds ~check quotient certified_bounds)
               quotient.Population.net profile in
             let after=Symbolic.required_variables quotient_plan in
             if Z.geq after before || Z.gt after Config.symbolic_variable_limit then None
             else Some(quotient,quotient_plan,after)
           with Status.Error(Status.Unsupported,_) -> None)quotients in
         match List.sort(fun(_,_,a)(_,_,b)->Z.compare a b)choices with
         | (quotient,quotient_plan,after)::_->
           let rec fixed_point quotient quotient_plan variables depth =
             if not fireability_population || depth>=16 then quotient,quotient_plan,variables
             else begin
               check();
               let observed=Array.make(Array.length quotient.Population.net.Petri.places)false in
               let families=try Symmetry.detect_coupled ~check ~observed quotient.Population.net
                 with Status.Error _->[] in
               let families=List.filter(fun family->family.Symmetry.local &&
                 Array.for_all(fun member->Array.for_all(fun p->not quotient.population_places.(p))member)
                   family.members)families in
               let rec subsets (chosen:Symmetry.family list) (remaining:Symmetry.family list) acc=match remaining with
                 | []->if chosen=[] then acc else List.rev chosen::acc
                 | family::tail->
                   let acc=subsets chosen tail acc in
                   let disjoint=List.for_all(fun other->
                     let used=Hashtbl.create 32 in
                     Array.iter(Array.iter(fun p->Hashtbl.replace used p ()))other.Symmetry.members;
                     Array.for_all(fun member->Array.for_all(fun p->not(Hashtbl.mem used p))member)family.members)chosen in
                   if disjoint then subsets(family::chosen)tail acc else acc in
               let candidates=subsets [] families [] in
               let next=List.filter_map(fun set->
                 match Population.build ~check quotient.net set with
                 | None->None
                 | Some layer->Option.bind(Population.compose quotient layer)(fun combined->
                   let properties_ok=match properties with
                     | None->false
                     | Some path when config.exam="LTLFireability" ->
                       Population.ltl_properties_preserved combined path
                     | Some path->(try Option.is_some(Population.map_properties combined (Property.load path))
                                   with Status.Error _ | Sys_error _->false) in
                   if not properties_ok then None else
                   try
                     let candidate_plan=Symbolic.prepare ~check ?progress ~marking_certificates:true
                       ~certified_bounds:(Population.map_bounds ~check combined certified_bounds)
                       layer.net profile in
                     let cost=Symbolic.required_variables candidate_plan in
                     if Z.geq cost variables then None else Some(combined,candidate_plan,cost)
                   with Status.Error(Status.Unsupported,_) -> None))candidates
                 |> List.sort(fun(_,_,a)(_,_,b)->Z.compare a b) in
               match next with
               | (next_quotient,next_plan,next_cost)::_->
                 fixed_point next_quotient next_plan next_cost (depth+1)
               | []->quotient,quotient_plan,variables
             end in
           let quotient,quotient_plan,after=fixed_point quotient quotient_plan after 0 in
           Ok(quotient,quotient_plan,after)
         | []->Error "population_did_not_reduce_variables") in
  match aggregate with
  | Ok(quotient,plan,after)->
    let report={report with after;order_reason="population_layout";aggregate_reason="applied"} in
    Symmetric_plan(profile,plan,reason,net,report,Some quotient)
  | Error aggregate_reason->
    let report={report with aggregate_reason} in
    let plan,report=
      match detection_failure with
      | Some order_reason->plan,{report with order_reason}
      | None when families=[]->plan,report
      | None when config.exam="StateSpace" && config.order<>Config.defaults.order->
        plan,{report with order_reason="configured_state_space_order"}
      | None when Z.gt before (Z.of_int 512) || Array.length net.Petri.transitions>1024 ->
        plan,{report with order_reason="probe_size_limit"}
      | None->match Symmetry_order.candidate net profile plan families with
      | None->plan,{report with order_reason="same_order"}
      | Some candidate->
        Option.iter(fun emit->emit "symmetry_order_probe")progress;
        let measure plan=
          try Some(Symmetry_order.measure_c68mt ~check net profile plan)
          with Symmetry_order.Probe_limit _ | Out_of_memory -> None in
        let baseline_measurement=measure plan in
        let candidate_measurement=Option.bind baseline_measurement (fun _->measure candidate) in
        let report={report with baseline_measurement;candidate_measurement} in
        match baseline_measurement,candidate_measurement with
        | Some baseline,Some measured when Symmetry_order.improves ~baseline measured->
          candidate,{report with chosen_order="symmetry";order_reason="improved_sample"}
        | Some _,Some _->plan,{report with order_reason="sample_did_not_improve"}
        | _->plan,{report with order_reason="probe_budget"} in
    if families<>[] || exceeds_limit || config.diagnostics || Option.is_some detection_failure || fireability_population then
      Symmetric_plan(profile,plan,reason,net,report,None)
    else Symbolic_plan(profile,plan,reason)

let select ~check ?progress ?floor_bounds ?certified_bounds ?certified_sums ?properties ?generic_formula
    ?colored_model_path ?pending_properties ?pending_ids ?(allow_population=true) net (config : Config.t) =
  if not config.auto_strat then
    Symbolic_plan(config,Symbolic.prepare ~check ?progress ?floor_bounds ?certified_bounds ?certified_sums net config,"manual")
  else
    let structural =
      if config.bounds<>"certified" || Option.is_some floor_bounds || Option.is_some generic_formula then None
      else match config.exam with
      | "Liveness" | "QuasiLiveness" ->
        Option.map (fun proof->Marked_graph(config,proof)) (Marked_graph_liveness.prove ~check net)
      | _->None in
    match structural with
    | Some selected->selected
    | None->
      let comparisons=
        match generic_formula,properties,config.exam with
        | Some formula,_,_->[formula]
        | None,Some path,("CTLCardinality" | "ReachabilityCardinality" | "LTLCardinality")->
          let load=if config.exam="LTLCardinality" then Property.load_ltl else Property.load in
          (try
             load path |> List.filter_map(fun (p:Property.t)->
               if Option.fold ~none:true ~some:(List.mem p.id) pending_ids then Some p.formula else None)
           with Status.Error((Status.Unsupported | Status.Invalid_input),_) | Sys_error _->[])
        | _->[] in
      let comparison_supports=match comparisons with
        | []->None
        | _->Some(fun reduction->
          try Property.ordering_comparisons ~check net comparisons reduction
          with Status.Error(Status.Invalid_input,_)->[]) in
      let profile,plan,reason=prepare ~check ?progress ?floor_bounds ?certified_bounds ?certified_sums
        ?pending_properties ?comparison_supports net config in
      let profile,plan,order_reason=probe_bit_order ~check net profile plan in
      let reason=if order_reason="" then reason else reason^"_"^order_reason in
      symmetry_plan ~check ?progress ?floor_bounds ?certified_bounds ?properties ?generic_formula ?colored_model_path
        ~allow_population net config profile plan reason

let symmetry_json net report =
  let measurement=Option.fold ~none:`Null ~some:Symmetry_order.to_json in
  let family_limit=64 and process_limit=16 and place_limit=64 in
  let families=List.mapi(fun i family->i,family)report.families
    |> List.filter_map(fun(i,family)->if i>=family_limit then None else
      let processes=Array.to_list(Array.mapi(fun j places->j,places)family.Symmetry.members)
        |> List.filter_map(fun(j,places)->if j>=process_limit then None else
          let ids=Array.to_list(Array.mapi(fun k p->k,p)places)
            |> List.filter_map(fun(k,p)->if k>=place_limit then None else Some(`String net.Petri.places.(p).id)) in
          Some(`Assoc["places",`List ids;"place_count",`Int(Array.length places);
            "places_truncated",`Bool(Array.length places>place_limit)])) in
      Some(`Assoc["copies",`Int(Array.length family.members);"local",`Bool family.local;
        "processes",`List processes;
        "processes_truncated",`Bool(Array.length family.members>process_limit)])) in
  `Assoc["families",`List families;"families_truncated",`Bool(List.length report.families>family_limit);
    "detection_method",`String report.detection_method;
    "detection_status",`String report.detection_status;
    "certified_family_count",`Int(List.length report.families);
    "chosen_order",`String report.chosen_order;"order_reason",`String report.order_reason;
    "aggregation_reason",`String report.aggregate_reason;
    "variables_before",`Int(Z.to_int report.before);"variables_after",`Int(Z.to_int report.after);
    "baseline",measurement report.baseline_measurement;
    "candidate",measurement report.candidate_measurement]

let diagnostic_prefix limit values =
  let rec take n = function
    | _ when n<=0 -> []
    | [] -> []
    | value::rest -> value::take(n-1)rest in
  take limit values

let rec integer_json = function
  | Property.Constant value->`Assoc["op",`String "constant";"value",`String(Z.to_string value)]
  | Property.Tokens places->`Assoc["op",`String "tokens";
      "places",`List(List.map(fun id->`String id)(diagnostic_prefix 64 places));
      "place_count",`Int(List.length places);"places_truncated",`Bool(List.length places>64)]
  | Property.Sum terms->`Assoc["op",`String "sum";"terms",`List(List.map integer_json(diagnostic_prefix 64 terms));
      "term_count",`Int(List.length terms);"terms_truncated",`Bool(List.length terms>64)]
  | Property.Product terms->`Assoc["op",`String "product";"terms",`List(List.map integer_json(diagnostic_prefix 64 terms));
      "term_count",`Int(List.length terms);"terms_truncated",`Bool(List.length terms>64)]
  | Property.Difference(left,right)->`Assoc["op",`String "difference";"left",integer_json left;"right",integer_json right]

let rec formula_json = function
  | Property.True->`Assoc["op",`String "true"]
  | Property.False->`Assoc["op",`String "false"]
  | Property.Deadlock->`Assoc["op",`String "deadlock"]
  | Property.Fireable ids->`Assoc["op",`String "fireable";"transition_count",`Int(List.length ids)]
  | Property.Le(left,right)->`Assoc["op",`String "less_or_equal";"left",integer_json left;"right",integer_json right]
  | Property.Neg operand->`Assoc["op",`String "not";"operand",formula_json operand]
  | Property.And operands->`Assoc["op",`String "and";"operands",`List(List.map formula_json(diagnostic_prefix 64 operands));
      "operand_count",`Int(List.length operands);"operands_truncated",`Bool(List.length operands>64)]
  | Property.Or operands->`Assoc["op",`String "or";"operands",`List(List.map formula_json(diagnostic_prefix 64 operands));
      "operand_count",`Int(List.length operands);"operands_truncated",`Bool(List.length operands>64)]
  | Property.EX operand->`Assoc["op",`String "EX";"operand",formula_json operand]
  | Property.AX operand->`Assoc["op",`String "AX";"operand",formula_json operand]
  | Property.EF operand->`Assoc["op",`String "EF";"operand",formula_json operand]
  | Property.AF operand->`Assoc["op",`String "AF";"operand",formula_json operand]
  | Property.EG operand->`Assoc["op",`String "EG";"operand",formula_json operand]
  | Property.AG operand->`Assoc["op",`String "AG";"operand",formula_json operand]
  | Property.EU(left,right)->`Assoc["op",`String "EU";"left",formula_json left;"right",formula_json right]
  | Property.AU(left,right)->`Assoc["op",`String "AU";"left",formula_json left;"right",formula_json right]

let selected_plan = function
  | Symbolic_plan(_,plan,_) | Symmetric_plan(_,plan,_,_,_,_)->Some plan
  | Combinatorial _ | Marked_graph _->None

let selection_net default = function
  | Symmetric_plan(_,_,_,_,_,Some population)->population.Population.net
  | Symmetric_plan(_,_,_,net,_,None)->net
  | _->default

let plan_layout_json net profile plan =
  let place i=`String net.Petri.places.(i).id in
  match plan with
  | Symbolic.Reduced(reduction,layout,_)->
    let groups=Reduction.groups reduction in
    let groups_json=`List(Array.to_list(Array.mapi(fun i group->
      `Assoc["index",`Int i;
        "kind",`String(match group.Reduction.kind with Reduction.Counter->"counter"|Reduction.Exclusive->"exclusive");
        "places",`List(Array.to_list(Array.map place group.places));
        "bit_width",`String(Z.to_string layout.Layout.widths.(i));
        "exact",`Bool group.exact;"total",`String(Z.to_string group.total);
        "coefficients",`List(Array.to_list(Array.map(fun n->`String(Z.to_string n))group.coefficients))]
    )groups)) in
    let layout_json=match Layout.to_json layout with `Assoc fields->
      let costs=if profile.Config.encoding="binary" &&
          List.mem profile.exam ["LTLCardinality";"LTLFireability"] &&
          Z.leq layout.required Config.symbolic_variable_limit then
        let interleaved=Layout.bit_order layout and contiguous=Layout.contiguous_positions layout in
        let positions=Symbolic_layout.state_positions profile layout in
        ["field_order",`String(if positions=contiguous then "contiguous"
           else if positions=interleaved then "bit_interleaved" else "custom");
         "strict_bound_nodes_interleaved",`String(Z.to_string(Layout.bound_domain_nodes reduction layout interleaved));
         "strict_bound_nodes_contiguous",`String(Z.to_string(Layout.bound_domain_nodes reduction layout contiguous))]
        else [] in
      `Assoc(fields @ costs) in
    ["layout",layout_json;"place_groups",groups_json;
     "reduction",Reduction.to_json ~required:layout.required net reduction]
  | Symbolic.Legacy legacy->
    let compressed=profile.Config.encoding="nupn" in
    let bounds=Symbolic.legacy_bounds legacy in
    let groups=Symbolic.legacy_groups legacy in
    let width places=if compressed then Z.of_int(max 1(Z.numbits(Z.of_int(Array.length places))))
      else if profile.encoding="binary" then Z.of_int(max 1(Z.numbits bounds.(places.(0))))
      else Z.succ bounds.(places.(0)) in
    let groups=`List(List.mapi(fun i places->
      `Assoc["index",`Int i;"kind",`String(if compressed then "nupn_unit" else "place");
        "places",`List(Array.to_list(Array.map place places));
        "bit_width",`String(Z.to_string(width places))])groups) in
    let place_bounds=`List(Array.to_list(Array.mapi(fun i bound->
      `Assoc["place",`String net.Petri.places.(i).id;"bound",`String(Z.to_string bound)])bounds)) in
    ["layout",`Assoc(["paired_variables",`String(Z.to_string(Symbolic.legacy_required legacy));
       "state_variables",`String(Z.to_string(Z.div (Symbolic.legacy_required legacy) (Z.of_int 2)));
       "compressed_nupn",`Bool compressed] @
       (match Symbolic.legacy_ordering legacy with None->[] | Some report->["variable_order",Transition_order.report_json report]));
     "place_groups",groups;"place_bounds",place_bounds]

let model_shape_json net =
  let pre_arcs=Array.fold_left(fun total tr->total+List.length tr.Petri.pre)0 net.Petri.transitions in
  let post_arcs=Array.fold_left(fun total tr->total+List.length tr.Petri.post)0 net.transitions in
  `Assoc["places",`Int(Array.length net.places);"transitions",`Int(Array.length net.transitions);
    "pre_arcs",`Int pre_arcs;"post_arcs",`Int post_arcs]

let property_analysis_json net path =
  try
    let properties=Property.load path in
    let sample_limit=64 and exact_reference_limit=100_000 in
    let distinct=Hashtbl.create 1024 and samples=ref [] and distinct_count=ref 0
    and exact=ref true and occurrences=ref 0 in
    let remember id=
      incr occurrences;
      if not(Hashtbl.mem distinct id) then begin
        if Hashtbl.length distinct<exact_reference_limit then begin
          Hashtbl.add distinct id ();
          incr distinct_count;
          if List.length !samples<sample_limit then samples:=id::!samples
        end else exact:=false
      end in
    let property_json (property:Property.t)=
      let atoms=fireability_atoms property.formula in
      let property_unique=Hashtbl.create 32 and property_unique_count=ref 0 in
      let property_unique_exact=ref true in
      let add_unique id=
        if not(Hashtbl.mem property_unique id) then begin
          if Hashtbl.length property_unique<exact_reference_limit then begin
            Hashtbl.add property_unique id ();
            incr property_unique_count
          end else property_unique_exact:=false
        end in
      let take_sample values =
        let rec take n = function
          | _ when n=0 -> []
          | [] -> []
          | value::rest -> `String value::take(n-1)rest in
        `List(take sample_limit values) in
      let atom_samples=List.mapi(fun i atom->
        List.iter(fun id->remember id;add_unique id)atom;
        i,take_sample atom)atoms
        |> List.filter_map(fun(i,value)->if i<sample_limit then Some value else None) in
      `Assoc["id",`String property.id;"formula",formula_json property.formula;
        "fireability_atoms",`List atom_samples;
        "distinct_fireable_transitions",`Int !property_unique_count;
        "fireability_count_exact",`Bool !property_unique_exact;
        "fireability_atom_count",`Int(List.length atoms);
        "fireability_atoms_truncated",`Bool(List.length atoms>sample_limit || List.exists(fun ids->List.length ids>sample_limit)atoms)] in
    let property_jsons=List.map property_json properties in
    let sampled=List.rev !samples in
    let sampled_set=Hashtbl.create(List.length sampled) in
    List.iter(fun id->Hashtbl.replace sampled_set id ())sampled;
    let known=Hashtbl.create(List.length sampled) in
    Array.iter(fun (tr:Petri.transition)->
      if Hashtbl.mem sampled_set tr.id then Hashtbl.replace known tr.id tr)net.Petri.transitions;
    let arc_json arcs=`List(List.map(fun(place,weight)->
      `Assoc["place",`String net.Petri.places.(place).id;"weight",`String(Z.to_string weight)])
      (diagnostic_prefix sample_limit arcs)) in
    let transition_details=`List(List.filter_map(fun id->Option.map(fun (tr:Petri.transition)->
      `Assoc["id",`String id;"pre",arc_json tr.pre;"post",arc_json tr.post;"delta",arc_json tr.delta])
      (Hashtbl.find_opt known id))sampled) in
    let unknown=List.filter(fun id->not(Hashtbl.mem known id))sampled in
    `Assoc["properties",`List property_jsons;
      "property_count",`Int(List.length properties);
      "distinct_referenced_transitions",`Int !distinct_count;
      "reference_counts_exact",`Bool !exact;
      "referenced_transition_occurrences",`Int !occurrences;
      "referenced_transition_sample",`List(List.map(fun id->`String id)sampled);
      "referenced_transition_details",transition_details;
      "transition_details_truncated",`Bool(not !exact || !distinct_count>sample_limit);
      "unknown_transition_ids",`List(List.map(fun id->`String id)unknown);
      "unknown_transition_ids_truncated",`Bool(not !exact || List.length sampled< !distinct_count);
      "unreferenced_transition_count",`Int(max 0 (Array.length net.transitions - !distinct_count));
      "unreferenced_count_exact",`Bool !exact]
  with Status.Error _ | Sys_error _ -> `Null

let compact_diagnostic_json value =
  let limit=64 in
  let rec take n values = match n,values with
    | 0,_ | _,[] -> []
    | n,value::rest -> value::take(n-1)rest in
  let rec compact = function
    | `Assoc fields ->
      let compacted=List.concat_map(fun(key,value)->match value with
        | `List values when List.length values>limit ->
          [key,`List(List.map compact(take limit values));
           key^"_truncated",`Bool true;key^"_total",`Int(List.length values)]
        | _->[key,compact value])fields in
      `Assoc compacted
    | `List values when List.length values>limit ->
      `List(List.map compact(take limit values))
    | `List values -> `List(List.map compact values)
    | value -> value in
  compact value

let enrich_selection json fields = match json with
  | `Assoc entries->`Assoc(entries@fields)
  | _->json

let describe_selection ?net ?properties selection =
  let base=match selection with
    | Symbolic_plan(profile,plan,reason) -> describe profile plan reason
    | Symmetric_plan(profile,plan,reason,net,report,_) ->
      describe ~details:["symmetry",symmetry_json net report] profile plan reason
    | Combinatorial(config,_) ->
      `Assoc["reason",`String "paired_transfer_ring";"implementation",`String "combinatorial";
             "variables",`Null;"options",Config.to_json config]
    | Marked_graph(config,_) ->
      `Assoc["reason",`String "marked_graph_liveness";"implementation",`String "marked_graph";
             "variables",`Int 0;"options",Config.to_json config] in
  match net,selected_plan selection with
  | Some source_net,Some plan->
    let analyzed_net=selection_net source_net selection in
    let structural=["analysis_schema_version",`Int 1;
      "source_model",model_shape_json source_net;
      "encoded_model",model_shape_json analyzed_net;
      "encoding_analysis",`Assoc(plan_layout_json analyzed_net (match selection with
        | Symbolic_plan(profile,_,_) | Symmetric_plan(profile,_,_,_,_,_)->profile
        | _->Config.defaults) plan)] in
    let properties=Option.fold ~none:[] ~some:(fun path->
      ["property_analysis",property_analysis_json source_net path])properties in
    compact_diagnostic_json (enrich_selection base (structural@properties))
  | _->compact_diagnostic_json base
