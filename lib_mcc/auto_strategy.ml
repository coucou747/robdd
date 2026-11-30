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
  let supports=Array.mapi(fun t (tr:Petri.transition)->
    check();
    if (Reduction.disabled_transitions reduction).(t) || (Reduction.transition_representative reduction).(t)<>t then []
    else List.concat_map(fun place->support.(place))(Petri.Arcs.touched tr)
      |> List.sort_uniq Int.compare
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

(* Profiles with measured results, before testing any symmetry-guided order. *)
let prepare ~check ?progress ?floor_bounds net config =
  let binary={config with Config.auto_strat=false; seed_repeated_bounds=Some false;
    encoding="binary"; order="pnml";
    relation="local"; representation="auto"; reduction="structural";
    strategy="bfs-frontier"; temporaries="shared"} in
  let nupn=
    if config.exam<>"StateSpace" || Option.is_some floor_bounds || not(Z.equal config.bound Z.one)
    then None
    else
      let profile={binary with encoding="nupn"; order="force"; relation="groups-fixed-mask";
        relation_group_divisor=4; temporaries="auto"} in
      try
        let plan=Symbolic.prepare ~check ?progress net profile in
        if Config.fits Config.C68mt (Symbolic.required_variables plan) then Some(profile,plan) else None
      with Status.Error(Status.Unsupported,_) -> None in
  match nupn with
  | Some(profile,plan)->profile,plan,"certified_nupn"
  | None->
    let adaptive=Option.is_some floor_bounds in
    let binary=if adaptive then {binary with strategy="chaining";temporaries="auto"} else binary in
    let probe=config.bounds="certified" && config.seed_repeated_bounds<>Some false in
    let binary={binary with seed_repeated_bounds=Some probe} in
    let plan=Symbolic.prepare ~check ?progress ?floor_bounds net binary in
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
    let profile=if expensive_guard then {binary with order="bit-interleaved"} else binary in
    let reason=match adaptive,expensive_guard with
      | true,true->"adaptive_bounds_and_affine_guard"
      | true,false->"adaptive_bounds"
      | false,true->"affine_guard"
      | false,false->"binary_default" in
    let block_size=match plan with
      | Symbolic.Legacy _->None
      | Symbolic.Reduced(reduction,layout,_)->component_block_size ~check net reduction layout in
    match block_size with
    | None->profile,plan,reason
    | Some group->
      {profile with strategy="block-closure";event_groups="component";group},
      plan,"independent_components"

let describe ?(details=[]) profile plan reason =
  let required=Symbolic.required_variables plan in
  let backend=Config.backend required in
  `Assoc(details @ ["reason",`String reason;"options",Config.to_json profile;
    "variables",`Int(Z.to_int required);
    "implementation",`String(Config.backend_name backend)])

type symmetry = {
  families : Symmetry.family list;
  before : Z.t;
  after : Z.t;
  chosen_order : string;
  order_reason : string;
  aggregate_reason : string;
  baseline_measurement : Symmetry_order.measurement option;
  candidate_measurement : Symmetry_order.measurement option;
}

type selection =
  | Symbolic_plan of Config.t * Symbolic.plan * string
  | Symmetric_plan of Config.t * Symbolic.plan * string * Petri.t * symmetry * Population.t option
  | Combinatorial of Config.t * Paired_transfer_ring.t
  | Marked_graph of Config.t * Marked_graph_liveness.t

let symmetry_plan ~check ?progress ?floor_bounds ?properties ?generic_formula
    ~allow_population net config profile plan reason =
  let before=Symbolic.required_variables plan in
  let exceeds_limit=not(Config.fits Config.C68mt before) in
  let report={families=[];before;after=before;chosen_order=profile.Config.order;
    order_reason="no_proven_symmetry";aggregate_reason="within_native_capacity";
    baseline_measurement=None;candidate_measurement=None} in
  Option.iter(fun emit->emit "symmetry_detection")progress;
  let observations=
    try Some(Property.observed_places ~check ?properties ?generic_formula net config.Config.exam)
    with Status.Error((Status.Unsupported | Status.Invalid_input),_) | Sys_error _ -> None in
  let deadline=Unix.gettimeofday()+.5. in
  let exception Detection_limit in
  let families,detection_failure=match observations with
    | None->[],Some "property_observations_unavailable"
    | Some observed->
      try
        Symmetry.detect ~check:(fun()->
          check();if Unix.gettimeofday()>deadline then raise Detection_limit) ~observed net,None
      with Detection_limit -> [],Some "detection_budget" in
  let report={report with families} in
  let aggregate =
    match exceeds_limit,detection_failure with
    | false,_->Error "within_native_capacity"
    | true,Some failure->Error failure
    | true,None when families=[]->Error "no_proven_symmetry"
    | true,None->
    if Option.is_some generic_formula ||
      not(List.mem config.exam ["StateSpace";"ReachabilityDeadlock";"OneSafe"]) then
      Error "unsupported_exam"
    else if not allow_population then Error "population_bounds_overflow"
    else if Option.is_some floor_bounds || config.bounds<>"certified" then Error "incompatible_bounds"
    else
      match Population.build ~check net families with
      | None->Error "no_proven_local_population"
      | Some quotient->
        Option.iter(fun emit->emit "population_layout")progress;
        let quotient_plan=Symbolic.prepare ~check ?progress quotient.net profile in
        let after=Symbolic.required_variables quotient_plan in
        if Z.geq after before then Error "population_did_not_reduce_variables"
        else if not(Config.fits Config.C68mt after) then Error "population_exceeds_native_capacity"
        else Ok(quotient,quotient_plan,after) in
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
      | None when Z.gt before (Z.of_int 512) || Array.length net.Petri.transitions>1024 ->
        plan,{report with order_reason="probe_size_limit"}
      | None->match Symmetry_order.candidate net profile plan families with
      | None->plan,{report with order_reason="same_order"}
      | Some candidate->
        Option.iter(fun emit->emit "symmetry_order_probe")progress;
        let measure plan=
          try Some(Symmetry_order.measure ~check net profile plan)
          with Symmetry_order.Probe_limit | Out_of_memory -> None in
        let baseline_measurement=measure plan in
        let candidate_measurement=Option.bind baseline_measurement (fun _->measure candidate) in
        let report={report with baseline_measurement;candidate_measurement} in
        match baseline_measurement,candidate_measurement with
        | Some baseline,Some measured when Symmetry_order.improves ~baseline measured->
          candidate,{report with chosen_order="symmetry";order_reason="improved_sample"}
        | Some _,Some _->plan,{report with order_reason="sample_did_not_improve"}
        | _->plan,{report with order_reason="probe_budget"} in
    if families<>[] || exceeds_limit || config.diagnostics || Option.is_some detection_failure then
      Symmetric_plan(profile,plan,reason,net,report,None)
    else Symbolic_plan(profile,plan,reason)

let select ~check ?progress ?floor_bounds ?properties ?generic_formula
    ?(allow_population=true) net (config : Config.t) =
  if not config.auto_strat then
    Symbolic_plan(config,Symbolic.prepare ~check ?progress ?floor_bounds net config,"manual")
  else
    let structural =
      if config.bounds<>"certified" || Option.is_some floor_bounds || Option.is_some generic_formula then None
      else match config.exam with
      | "Liveness" | "QuasiLiveness" ->
        Option.map (fun proof->Marked_graph(config,proof)) (Marked_graph_liveness.prove ~check net)
      | "StateSpace" when not config.diagnostics ->
        Option.map (fun ring->Combinatorial(config,ring)) (Paired_transfer_ring.detect ~check net)
      | _->None in
    match structural with
    | Some selected->selected
    | None->
      let profile,plan,reason=prepare ~check ?progress ?floor_bounds net config in
      symmetry_plan ~check ?progress ?floor_bounds ?properties ?generic_formula
        ~allow_population net config profile plan reason

let symmetry_json net report =
  let measurement=Option.fold ~none:`Null ~some:Symmetry_order.to_json in
  `Assoc["families",Symmetry.to_json net report.families;
    "chosen_order",`String report.chosen_order;"order_reason",`String report.order_reason;
    "aggregation_reason",`String report.aggregate_reason;
    "variables_before",`Int(Z.to_int report.before);"variables_after",`Int(Z.to_int report.after);
    "baseline",measurement report.baseline_measurement;
    "candidate",measurement report.candidate_measurement]

let describe_selection = function
  | Symbolic_plan(profile,plan,reason) -> describe profile plan reason
  | Symmetric_plan(profile,plan,reason,net,report,_) ->
    describe ~details:["symmetry",symmetry_json net report] profile plan reason
  | Combinatorial(config,_) ->
    `Assoc["reason",`String "paired_transfer_ring";"implementation",`String "combinatorial";
           "variables",`Null;"options",Config.to_json config]
  | Marked_graph(config,_) ->
    `Assoc["reason",`String "marked_graph_liveness";"implementation",`String "marked_graph";
           "variables",`Int 0;"options",Config.to_json config]
