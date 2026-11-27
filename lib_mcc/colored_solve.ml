let eligible (config:Config.t) =
  config.bounds="certified" && not config.diagnostics &&
  List.mem config.exam ["StateSpace";"ReachabilityCardinality";"ReachabilityFireability";
                        "CTLCardinality";"CTLFireability"]

let symmetry config plan =
  if config.Config.exam="StateSpace" then None else Colored_slots.Symmetry.create plan

let choice config plan =
  let reason=if Option.is_some(symmetry config plan) then "parametric_colored_symmetry"
    else "parametric_colored_slots" in
  `Assoc["reason",`String reason;"implementation",`String "colored_slots";
         "variables",`Null;"options",Config.to_json config]

let certificate (plan:Colored_slots.plan) =
  `Assoc["kind",`String "certified_colored_slots";"projection_states",`Int plan.projection_states;
         "optional_payload_slots",`String(Z.to_string plan.payload_slots);
         "dense_tuple_slots",`String(Z.to_string plan.dense_slots)]

let verdicts ~check ~properties (plan:Colored_slots.plan) (graph:Colored_slots.graph) =
  let places=Colored_slots.index (Array.to_list(Array.map(fun (p:Colored_slots.place)->p.id)plan.places)) in
  let events=Colored_slots.index (Array.to_list(Array.map(fun (e:Colored_slots.event)->e.id)plan.events)) in
  let lookup kind table id=match Hashtbl.find_opt table id with
    | Some i->i | None->Status.fail Invalid_input ("unknown "^kind^" "^id) in
  let atom i = function
    | Property.Fireable ids->
      let ids=List.map(lookup "transition" events)ids in
      List.exists(fun(event,_)->List.mem event ids)graph.edges.(i)
    | Property.Le(left,right)->
      let tokens ids=List.fold_left(fun total id->
          let p=lookup "place" places id in Z.add total (Colored_slots.token_total plan graph.markings.(i) p))
          Z.zero ids in
      Z.leq (Property.eval_integer_with tokens left) (Property.eval_integer_with tokens right)
    | _->invalid_arg "colored atomic formula" in
  let evaluate=Explicit_ctl.make ~check graph.edges ~atom in
  List.map(fun (p:Property.t)->p.id, `Bool ((evaluate p.formula).(0))) properties

let run ~start ~parsed ~check ?properties config (plan:Colored_slots.plan) =
  let symmetry=symmetry config plan in
  let choice=choice config plan in
  Progress.write "auto-strategy-history.json" (`List[choice]);
  let inputs=if config.Config.exam="StateSpace" then [] else
      match properties with
      | Some path->Property.load path
      | None->Status.fail Invalid_input "--properties is required" in
  let identifiers=Petri.{
      places=Array.map(fun (p:Colored_slots.place)->{id=p.id;initial=Z.zero})plan.places;
      transitions=Array.map(fun (e:Colored_slots.event)->Arcs.transition e.id [] [])plan.events;
      metadata=[]} in
  let validate=Property.validator identifiers in
  List.iter(fun (p:Property.t)->validate p.formula)inputs;
  let progress=Progress.create ~started:start () in
  let details=["auto_strategy",choice;"proof",certificate plan] in
  let prepared=Unix.gettimeofday() in
  let current_round=ref 0 in
  let checkpoint round stored=
      progress ~details:(("stored_markings",`Int stored)::details) "solve" (Some("round "^string_of_int round)) in
  let on_round round stored=
    current_round:=round;
    if round<=4 || round mod 16=0 then checkpoint round stored in
  let on_discover stored=if !current_round>0 then checkpoint !current_round stored in
  let graph=Colored_slots.explore ~check ~memory:(Config.memory_bytes config.memory)
      ?symmetry ~on_round ~on_discover plan in
  let solved=Unix.gettimeofday() in
  progress ~details "properties" None;
  let verdicts=if inputs=[] then [] else verdicts ~check ~properties:inputs plan graph in
  let deadlocks=Array.fold_left(fun n row->if row=[] then n+1 else n)0 graph.edges in
  check();
  let count n=`String(string_of_int n) in
  let states=count(Array.length graph.markings) and deadlocks=count deadlocks in
  let counts=match symmetry with
    | None->["states",states;"deadlocks",deadlocks]
    | Some _->["states",`Null;"deadlocks",`Null;"symmetry_states",states;"symmetry_deadlocks",deadlocks] in
  `Assoc (details @ [
    "implementation",`String "colored_slots";"verdicts",`Assoc verdicts;"reachability_complete",`Bool true;
    "auto_strategy_history",`List[choice];"bound_history",`List[];
    "nodes",`Null;"trace",`Null;"variables",`Null;
    "exploration",`Assoc["rounds",`Int graph.rounds];
    "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(prepared-.parsed);"solve",`Float(solved-.prepared);
                     "properties",`Float(Unix.gettimeofday()-.solved)]] @ counts)
