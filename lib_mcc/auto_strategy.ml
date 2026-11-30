(* Use encoded fields as vertices. An affine guard also reads the stored
   inputs of its reconstruction, including when testing token overflow. *)
let component_block_size ~check net (reduction:Reduction.t) (layout:Layout.t) =
  let vertices=Array.length reduction.groups in
  if vertices<2 || Array.length net.Petri.transitions<16 then None else
  let fields=Layout.groups_by_place (Array.length net.places) reduction.groups in
  let support=Array.map(fun gi->if gi<0 || Z.sign layout.widths.(gi)=0 then [] else [gi])fields in
  List.iter(fun (place,(expression:Petri_reduction.Equations.affine))->
    support.(place)<-List.concat_map(fun (stored,_)->support.(stored))expression.terms
  )reduction.equations;
  let supports=Array.mapi(fun t (tr:Petri.transition)->
    check();
    if reduction.disabled_transitions.(t) || reduction.transition_representative.(t)<>t then []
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

(* Profiles with measured results. The selector only runs numerical planning. *)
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
      | Symbolic.Reduced(reduction,_,_)->Array.exists Fun.id reduction.repeated_firing_floor
      | Symbolic.Legacy _->false in
    let enabled=probe && (raised || config.seed_repeated_bounds=Some true) in
    let binary={binary with seed_repeated_bounds=Some enabled} in
    let expensive_guard=match plan with
      | Symbolic.Legacy _->false
      | Symbolic.Reduced(reduction,_,_)->
        if reduction.equations=[] then false else
        let thresholds=Reduction.guard_thresholds net reduction in
        let estimate=Reduction.guard_estimator ~check ~thresholds net binary reduction in
        List.exists(fun (place,(equation:Petri_reduction.Equations.affine))->
          match equation.terms with
          | _::_::_ ->fst(estimate place equation)>=Reduction.guard_work_limit
          | _->false)reduction.equations in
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

let describe profile plan reason =
  let required=Symbolic.required_variables plan in
  let backend=Config.backend required in
  `Assoc["reason",`String reason;"options",Config.to_json profile;
    "variables",`Int(Z.to_int required);
    "implementation",`String(Config.backend_name backend)]

type selection =
  | Symbolic_plan of Config.t * Symbolic.plan * string
  | Combinatorial of Config.t * Paired_transfer_ring.t

let select ~check ?progress ?floor_bounds net (config : Config.t) =
  if not config.auto_strat then
    Symbolic_plan(config,Symbolic.prepare ~check ?progress ?floor_bounds net config,"manual")
  else
    let ring=
      if config.exam="StateSpace" && config.bounds="certified" && not config.diagnostics
         && Option.is_none floor_bounds then Paired_transfer_ring.detect ~check net
      else None in
    match ring with
    | Some ring -> Combinatorial(config,ring)
    | None ->
      let profile,plan,reason=prepare ~check ?progress ?floor_bounds net config in
      Symbolic_plan(profile,plan,reason)

let describe_selection = function
  | Symbolic_plan(profile,plan,reason) -> describe profile plan reason
  | Combinatorial(config,_) ->
    `Assoc["reason",`String "paired_transfer_ring";"implementation",`String "combinatorial";
           "variables",`Null;"options",Config.to_json config]
