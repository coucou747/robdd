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
  let interleaved=if config.Config.order="bit-interleaved" then Some(Layout.bit_order layout) else None in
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

(* Profiles with measured results, before testing any symmetry-guided order. *)
let prepare ~check ?progress ?floor_bounds net config =
  (* For large ReachabilityFireability nets, preserve transition-specific
     guards but compute forward/backward images from chunked union relations
     in common encoded frames. This avoids applying one image per transition. *)
  let factor_transition_relations =
    config.Config.exam="ReachabilityFireability" && Array.length net.Petri.transitions>100 in
  let binary={config with Config.auto_strat=false; seed_repeated_bounds=Some false;
    encoding="binary"; order="transition-interleaved";
    relation=(if factor_transition_relations then "partitioned" else "local");
    representation="auto"; reduction="structural";
    strategy="bfs-frontier";
    temporaries=(if factor_transition_relations then "auto" else "shared")} in
  let nupn=
    if config.exam<>"StateSpace" || Option.is_some floor_bounds || not(Z.equal config.bound Z.one)
    then None
    else
      let profile={binary with encoding="nupn"; order="transition-interleaved"; relation="groups-fixed-mask";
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
    let profile=binary in
    let reason=if factor_transition_relations then
        if expensive_guard then "transition_relation_factorization_and_affine_guard"
        else "transition_relation_factorization"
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
    match ((if factor_transition_relations then None else block_size),support_bands) with
    | None,None->profile,plan,reason
    | Some group,_->
      {profile with strategy="block-closure";event_groups="component";group},
      plan,"independent_components"
    | None,Some bands->
      {profile with strategy="block-closure";event_groups="support"},
      plan,Printf.sprintf "support_locality_%d_bands" bands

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
  let selected=List.concat(List.concat_map(fun (p:Property.t)->
    List.filter_map(fun ids->if List.length ids<=1000 then Some ids else None)
      (fireability_atoms p.formula))properties) in
  List.map(fun (members:int array array)->
    let owner=Hashtbl.create (Array.length net.places) in
    Array.iteri(fun member places->Array.iter(fun place->Hashtbl.replace owner place member)places)members;
    let pinned=Array.make(Array.length members)false in
    List.iter(fun id->
      check();
      match Array.find_opt(fun (tr:Petri.transition)->tr.id=id)net.transitions with
      | None->()
      | Some tr->List.iter(fun place->Option.iter(fun member->pinned.(member)<-true)
          (Hashtbl.find_opt owner place))(Petri.Arcs.touched tr))selected;
    Array.of_list(Array.to_list(Array.mapi(fun i member->i,member)members)
      |> List.filter_map(fun(i,member)->if pinned.(i) then None else Some member)))candidates
  |> List.filter(fun members->Array.length members>1)

let symmetry_plan ~check ?progress ?floor_bounds ?properties ?generic_formula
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
  let color_candidates = match fireability_population,colored_model_path with
    | true,Some path ->
      (try
         let candidates=Colored_slots.population_candidates ~check net path in
         let formulas=match properties with
           | Some property_path->Property.load property_path
           | None->[] in
         pin_property_members ~check net formulas candidates
         |> List.map(fun members->{Symmetry.members;local=true})
         |> Symmetry.verify_population_families ~check net
       with Status.Error _ | Sys_error _ -> [])
    | _ -> [] in
  let ltl_transition_labels=ref None in
  let families,detection_failure=match observations with
    | None->[],Some "property_observations_unavailable"
    | Some _ when fireability_population && Option.is_some colored_model_path ->
      color_candidates,None
    | Some observed->
      try
        let check_detection ()=
          check();if Unix.gettimeofday()>deadline then raise Detection_limit in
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
              let ids=Hashtbl.create(Array.length net.transitions) in
              Array.iteri(fun i (tr:Petri.transition)->Hashtbl.add ids tr.id i)net.transitions;
              let memberships=Array.make(Array.length net.transitions)[] in
              List.iter(fun (atom,i)->List.iter(fun id->Option.iter(fun t->
                memberships.(t)<-i::memberships.(t))(Hashtbl.find_opt ids id))atom)atom_index;
              Some(Array.map(fun labels->String.concat "," (List.map string_of_int(List.sort Int.compare labels)))memberships)
            with _->None) in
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
             let quotient_plan=Symbolic.prepare ~check ?progress quotient.Population.net profile in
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
                     let candidate_plan=Symbolic.prepare ~check ?progress layer.net profile in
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
    if families<>[] || exceeds_limit || config.diagnostics || Option.is_some detection_failure || fireability_population then
      Symmetric_plan(profile,plan,reason,net,report,None)
    else Symbolic_plan(profile,plan,reason)

let select ~check ?progress ?floor_bounds ?properties ?generic_formula
    ?colored_model_path ?(allow_population=true) net (config : Config.t) =
  if not config.auto_strat then
    Symbolic_plan(config,Symbolic.prepare ~check ?progress ?floor_bounds net config,"manual")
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
      let profile,plan,reason=prepare ~check ?progress ?floor_bounds net config in
      symmetry_plan ~check ?progress ?floor_bounds ?properties ?generic_formula ?colored_model_path
        ~allow_population net config profile plan reason

let symmetry_json net report =
  let measurement=Option.fold ~none:`Null ~some:Symmetry_order.to_json in
  `Assoc["families",Symmetry.to_json net report.families;
    "detection_method",`String report.detection_method;
    "detection_status",`String report.detection_status;
    "certified_family_count",`Int(List.length report.families);
    "chosen_order",`String report.chosen_order;"order_reason",`String report.order_reason;
    "aggregation_reason",`String report.aggregate_reason;
    "variables_before",`Int(Z.to_int report.before);"variables_after",`Int(Z.to_int report.after);
    "baseline",measurement report.baseline_measurement;
    "candidate",measurement report.candidate_measurement]

let rec integer_json = function
  | Property.Constant value->`Assoc["op",`String "constant";"value",`String(Z.to_string value)]
  | Property.Tokens places->`Assoc["op",`String "tokens";"places",`List(List.map(fun id->`String id)places)]
  | Property.Sum terms->`Assoc["op",`String "sum";"terms",`List(List.map integer_json terms)]
  | Property.Product terms->`Assoc["op",`String "product";"terms",`List(List.map integer_json terms)]
  | Property.Difference(left,right)->`Assoc["op",`String "difference";"left",integer_json left;"right",integer_json right]

let rec formula_json = function
  | Property.True->`Assoc["op",`String "true"]
  | Property.False->`Assoc["op",`String "false"]
  | Property.Deadlock->`Assoc["op",`String "deadlock"]
  | Property.Fireable ids->`Assoc["op",`String "fireable";"transition_count",`Int(List.length ids)]
  | Property.Le(left,right)->`Assoc["op",`String "less_or_equal";"left",integer_json left;"right",integer_json right]
  | Property.Neg operand->`Assoc["op",`String "not";"operand",formula_json operand]
  | Property.And operands->`Assoc["op",`String "and";"operands",`List(List.map formula_json operands)]
  | Property.Or operands->`Assoc["op",`String "or";"operands",`List(List.map formula_json operands)]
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
    ["layout",Layout.to_json layout;"place_groups",groups_json;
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
    let known=Hashtbl.create(Array.length net.Petri.transitions) in
    Array.iter(fun (tr:Petri.transition)->Hashtbl.replace known tr.id tr)net.transitions;
    let property_json (property:Property.t)=
      let atoms=fireability_atoms property.formula in
      let ids=List.concat atoms |> List.sort_uniq String.compare in
      `Assoc["id",`String property.id;"formula",formula_json property.formula;
        "fireability_atoms",`List(List.map(fun atom->`List(List.map(fun id->`String id)atom))atoms);
        "distinct_fireable_transitions",`Int(List.length ids);
        "unknown_transition_ids",`List(List.filter_map(fun id->
          if Hashtbl.mem known id then None else Some(`String id))ids)] in
    let references=List.concat_map(fun (property:Property.t)->
      fireability_atoms property.formula |> List.concat)properties |> List.sort_uniq String.compare in
    let known_references=List.filter(Hashtbl.mem known)references in
    let arc_json arcs=`List(List.map(fun(i,weight)->
      `Assoc["place",`String net.Petri.places.(i).id;"weight",`String(Z.to_string weight)])arcs) in
    let transition_details=`List(List.filter_map(fun id->Option.map(fun (tr:Petri.transition)->
      `Assoc["id",`String id;"pre",arc_json tr.pre;"post",arc_json tr.post;"delta",arc_json tr.delta])
      (Hashtbl.find_opt known id))references) in
    `Assoc["properties",`List(List.map property_json properties);
      "property_count",`Int(List.length properties);
      "distinct_referenced_transitions",`Int(List.length references);
      "referenced_transition_details",transition_details;
      "unreferenced_transition_count",`Int(max 0 (Array.length net.transitions-List.length known_references))]
  with Status.Error _ | Sys_error _ -> `Null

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
    enrich_selection base (structural@properties)
  | _->base
