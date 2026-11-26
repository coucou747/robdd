(* Profiles with measured results. The selector only runs numerical planning. *)
let prepare ~check ?progress ?floor_bounds net config =
  let binary={config with Config.auto_strat=false; encoding="binary"; order="pnml";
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
    let plan=Symbolic.prepare ~check ?progress ?floor_bounds net binary in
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
    profile,plan,reason

let describe profile plan reason =
  let required=Symbolic.required_variables plan in
  let backend=Config.backend required in
  `Assoc["reason",`String reason;"options",Config.to_json profile;
    "variables",`Int(Z.to_int required);
    "implementation",`String(Config.backend_name backend)]
