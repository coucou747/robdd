let eligible (config:Config.t) =
  config.bounds="certified" && not config.diagnostics &&
  List.mem config.exam ["StateSpace";"ReachabilityCardinality";"ReachabilityFireability";
                        "CTLCardinality";"CTLFireability"]

let symmetry config plan =
  if config.Config.exam="StateSpace" then None else Colored_slots.Symmetry.create plan

let cardinality_witnesses (config:Config.t) properties =
  if not config.auto_strat || config.exam<>"ReachabilityCardinality" || properties=[] then None
  else
    let queries=List.filter_map(fun (p:Property.t)->
        Option.map(fun (goal,answer)->p.id,goal,answer)(Property.cardinality_witness p.formula))
        properties in
    if List.length queries=List.length properties then Some queries else None

let choice ~witnesses config plan =
  let reason=if witnesses then "parametric_colored_cardinality_witnesses"
    else if Option.is_some(symmetry config plan) then "parametric_colored_symmetry"
    else "parametric_colored_slots" in
  `Assoc["reason",`String reason;"implementation",`String "colored_slots";
         "variables",`Null;"options",Config.to_json config]

let certificate (plan:Colored_slots.plan) =
  `Assoc["kind",`String "certified_colored_slots";"projection_states",`Int plan.projection_states;
         "optional_payload_slots",`String(Z.to_string plan.payload_slots);
         "dense_tuple_slots",`String(Z.to_string plan.dense_slots)]

let cardinality_observer (plan:Colored_slots.plan) queries ~proved ~found =
  let places=Colored_slots.index (Array.to_list(Array.map(fun (p:Colored_slots.place)->p.id)plan.places)) in
  let seen=Array.make (Array.length plan.places) (-1) in
  let totals=Array.make (Array.length plan.places) Z.zero in
  let current=ref Colored_slots.initial and index=ref (-1) in
  let total p =
    if seen.(p)<> !index then begin
      totals.(p)<-Colored_slots.token_total plan !current p;
      seen.(p)<- !index
    end;
    totals.(p) in
  let rec integer = function
    | Property.Constant n->(fun ()->n)
    | Property.Tokens names->
      let indices=List.map(Hashtbl.find places) names in
      (fun ()->List.fold_left(fun sum p->Z.add sum (total p))Z.zero indices)
    | Property.Sum xs->
      let args=List.map integer xs in
      (fun ()->List.fold_left(fun sum arg->Z.add sum (arg()))Z.zero args)
    | Property.Product xs->
      let args=List.map integer xs in
      (fun ()->List.fold_left(fun product arg->Z.mul product (arg()))Z.one args)
    | Property.Difference(a,b)->
      let a=integer a and b=integer b in
      (fun ()->Z.sub (a()) (b())) in
  let rec predicate = function
    | Property.True->(fun ()->true)
    | Property.False->(fun ()->false)
    | Property.Le(a,b)->
      let a=integer a and b=integer b in
      (fun ()->Z.leq (a()) (b()))
    | Property.Neg f->
      let f=predicate f in (fun ()->not(f()))
    | Property.And fs->
      let fs=List.map predicate fs in (fun ()->List.for_all (fun f->f())fs)
    | Property.Or fs->
      let fs=List.map predicate fs in (fun ()->List.exists (fun f->f())fs)
    | _->invalid_arg "expected a cardinality predicate" in
  let queries=List.map(fun (name,goal,answer)->
      let pending=if List.mem_assoc name proved then None else Some(predicate goal,ref false) in
      name,answer,pending)queries in
  let pending=List.filter_map(fun (_,_,pending)->pending)queries in
  let remaining=ref (List.length pending) in
  let observe id marking =
    current:=marking;
    index:=id;
    List.iter(fun (goal,observed)->
        if not !observed && goal() then begin
          observed:=true;incr found;decr remaining
        end)pending;
    !remaining=0 in
  let verdicts ()=List.map(fun (name,answer,pending)->
      let observed=Option.fold ~none:false ~some:(fun (_,observed)-> !observed)pending in
      name,`Bool (if observed then answer else not answer))queries in
  observe,verdicts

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
  let witnesses=cardinality_witnesses config inputs in
  let choice=choice ~witnesses:(Option.is_some witnesses) config plan in
  Progress.write "auto-strategy-history.json" (`List[choice]);
  let progress=Progress.create ~started:start () in
  let details=["auto_strategy",choice;"proof",certificate plan] in
  let proved=match witnesses with
    | None->[]
    | Some queries->
      progress ~details "prepare" (Some "cardinality_invariants");
      Colored_invariants.prove ~check ~timeout:config.timeout plan queries in
  let found=ref 0 in
  let witness_details ()=match witnesses with
    | None->[]
    | Some queries->["witnesses_found",`Int !found;"witness_targets",`Int(List.length queries);
                     "invariant_verdicts",`Assoc(List.map(fun (id,value)->id,`Bool value)proved)] in
  let prepared=Unix.gettimeofday() in
  let current_round=ref 0 in
  let checkpoint round stored=
      progress ~details:(("stored_markings",`Int stored)::details @ witness_details())
        "solve" (Some("round "^string_of_int round)) in
  let on_round round stored=
    current_round:=round;
    if round<=4 || round mod 16=0 then checkpoint round stored in
  let on_discover stored=if !current_round>0 then checkpoint !current_round stored in
  let memory=Config.memory_bytes config.memory in
  let traversal,evaluate=match witnesses with
    | Some queries->
      let on_marking,evaluate=cardinality_observer plan queries ~proved ~found in
      let traversal=Colored_slots.traverse ~check ~memory ?symmetry ~on_round ~on_discover ~on_marking plan in
      traversal,evaluate
    | None->
      let graph=Colored_slots.explore ~check ~memory ?symmetry ~on_round ~on_discover plan in
      let traversal=Colored_slots.{
          stored=Array.length graph.markings;
          deadlocks=Array.fold_left(fun n row->if row=[] then n+1 else n)0 graph.edges;
          rounds=graph.rounds;complete=true} in
      traversal,(fun ()->if inputs=[] then [] else verdicts ~check ~properties:inputs plan graph) in
  let solved=Unix.gettimeofday() in
  let measurements=("stored_markings",`Int traversal.stored)::witness_details() in
  progress ~details:(details @ measurements) "properties" None;
  let verdicts=evaluate() in
  check();
  let count n=`String(string_of_int n) in
  let states=if traversal.complete then count traversal.stored else `Null in
  let deadlocks=if traversal.complete then count traversal.deadlocks else `Null in
  let counts=match symmetry with
    | None->["states",states;"deadlocks",deadlocks]
    | Some _->["states",`Null;"deadlocks",`Null;"symmetry_states",states;"symmetry_deadlocks",deadlocks] in
  `Assoc (details @ [
    "implementation",`String "colored_slots";"verdicts",`Assoc verdicts;"reachability_complete",`Bool traversal.complete;
    "auto_strategy_history",`List[choice];"bound_history",`List[];
    "nodes",`Null;"trace",`Null;"variables",`Null;
    "exploration",`Assoc(("rounds",`Int traversal.rounds)::measurements);
    "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(prepared-.parsed);"solve",`Float(solved-.prepared);
                     "properties",`Float(Unix.gettimeofday()-.solved)]] @ counts)
