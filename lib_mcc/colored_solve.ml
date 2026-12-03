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
  `Assoc["kind",`String "certified_colored_slots";"projection_states",`Int (Colored_slots.projection_states plan);
         "optional_payload_slots",`String(Z.to_string (Colored_slots.payload_slots plan));
         "dense_tuple_slots",`String(Z.to_string (Colored_slots.dense_slots plan))]

let cardinality_observer (plan:Colored_slots.plan) queries ~proved ~record =
  let places=Colored_slots.index (Array.to_list(Array.map Colored_slots.place_id (Colored_slots.places plan))) in
  let seen=Array.make (Array.length (Colored_slots.places plan)) (-1) in
  let totals=Array.make (Array.length (Colored_slots.places plan)) Z.zero in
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
      let pending=if List.mem_assoc name proved then None else Some(goal,predicate goal,ref false) in
      name,answer,pending)queries in
  let pending=List.filter_map(fun (name,answer,pending)->
      Option.map(fun (goal,test,observed)->name,answer,goal,test,observed)pending)queries in
  let remaining=ref (List.length pending) in
  let observe method_ depth marking =
    current:=marking;
    incr index;
    List.iter(fun (name,answer,_,test,observed)->
        if not !observed && test() then begin
          observed:=true;decr remaining;
          record name answer method_ depth
        end)pending;
    !remaining=0 in
  let verdicts ()=List.map(fun (name,answer,pending)->
      let observed=Option.fold ~none:false ~some:(fun (_,_,observed)-> !observed)pending in
      name,`Bool (if observed then answer else not answer))queries in
  let open_targets ()=List.filter_map(fun (name,_,goal,_,observed)->
      if !observed then None else Some(name,goal,fun ()->not !observed))pending in
  observe,verdicts,open_targets

let focus ~check ~deadline ~memory ?symmetry ~observe ~on_target targets plan =
  if targets=[] || Unix.gettimeofday()>=deadline then 0 else
  let exception Budget in
  let ranked=try
      let check_score () =
        check();
        if Unix.gettimeofday()>=deadline then raise Budget in
      let score=Colored_witness.scores ~check:check_score plan in
      List.filter_map(fun (name,goal,is_open)->
          let score=score goal in
          match score Colored_slots.initial with
          | Some(lower,_) as initial when Z.gt lower Z.one->Some(initial,name,score,is_open)
          | _->None)targets
      |> List.stable_sort(fun (a,_,_,_) (b,_,_,_)->Colored_witness.compare_score b a)
    with Budget->[] in
  let rec visit remaining stored = function
    | []->stored
    | (_,name,score,is_open)::tail->
      let now=Unix.gettimeofday() in
      if now>=deadline then stored
      else if not(is_open()) then visit (remaining-1) stored tail
      else begin
        on_target name stored;
        let share=now+.(deadline-.now)/.float_of_int remaining in
        let seen=Colored_witness.search ~check ~deadline:share ~memory ?symmetry ~score
            ~observe:(fun depth marking->ignore(observe "greedy" depth marking)) ~is_open plan in
        visit (remaining-1) (stored+seen) tail
      end in
  visit (List.length ranked) 0 ranked

let verdicts ~check ~properties (plan:Colored_slots.plan) (graph:Colored_slots.graph) =
  let places=Colored_slots.index (Array.to_list(Array.map Colored_slots.place_id (Colored_slots.places plan))) in
  let events=Colored_slots.index (Array.to_list(Array.map Colored_slots.event_id (Colored_slots.events plan))) in
  let lookup kind table id=match Hashtbl.find_opt table id with
    | Some i->i | None->Status.fail Invalid_input ("unknown "^kind^" "^id) in
  let atom i = function
    | Property.Fireable ids->
      let ids=List.map(lookup "transition" events)ids in
      let selected=Array.make (Array.length (Colored_slots.events plan)) false in
      List.iter(fun event->selected.(event)<-true)ids;
      let found=ref false in
      Colored_slots.iter_edges graph i (fun event _->
          if selected.(event) then found:=true);
      !found
    | Property.Le(left,right)->
      let tokens ids=List.fold_left(fun total id->
          let p=lookup "place" places id in Z.add total (Colored_slots.token_total plan graph.markings.(i) p))
          Z.zero ids in
      Z.leq (Property.eval_integer_with tokens left) (Property.eval_integer_with tokens right)
    | _->invalid_arg "colored atomic formula" in
  let evaluate=Explicit_ctl.make_csr ~check graph.edge_offsets graph.edge_targets ~atom in
  List.map(fun (p:Property.t)->
    Property_result.publish (p.id, `Bool ((evaluate p.formula).(0)))) properties

(* Sound proofs on an explored prefix. Only positive existential witnesses and
   universal counterexamples can settle a result before the graph is complete. *)
let prefix_verdicts ~check ~properties (plan:Colored_slots.plan) (graph:Colored_slots.graph) =
  let places=Colored_slots.index (Array.to_list(Array.map Colored_slots.place_id (Colored_slots.places plan))) in
  let events=Colored_slots.index (Array.to_list(Array.map Colored_slots.event_id (Colored_slots.events plan))) in
  let lookup table kind id=match Hashtbl.find_opt table id with Some i->i | None->Status.fail Invalid_input ("unknown "^kind^" "^id) in
  let atom i = function
    | Property.Fireable ids->
      let selected=List.map(lookup events "transition")ids in
      let found=ref false in
      Colored_slots.iter_edges graph i (fun event _->if List.mem event selected then found:=true);
      !found
    | Property.Le(left,right)->
      let tokens ids=List.fold_left(fun total id->
        Z.add total (Colored_slots.token_total plan graph.markings.(i) (lookup places "place" id))) Z.zero ids in
      Z.leq (Property.eval_integer_with tokens left) (Property.eval_integer_with tokens right)
    | _->invalid_arg "colored atomic formula" in
  let n=Array.length graph.markings in
  let reachable goal =
    let seen=Array.make n false and pending=Queue.create() in
    seen.(0)<-true;Queue.push 0 pending;
    let found=ref false in
    while not(Queue.is_empty pending) && not !found do
      check();let i=Queue.pop pending in
      if goal i then found:=true else
      Colored_slots.iter_edges graph i (fun _ j->if not seen.(j) then (seen.(j)<-true;Queue.push j pending))
    done;!found in
  let rec prove state = function
    | Property.True->Some true | Property.False->Some false
    | Property.Fireable ids->
      let selected=List.map(lookup events "transition")ids in
      let found=ref false in
      Colored_slots.iter_edges graph state (fun event _->if List.mem event selected then found:=true);
      if !found then Some true
      else if state<graph.expanded_count then Some false else None
    | Property.Le _ as f->Some(atom state f)
    | Property.Neg f->Option.map not (prove state f)
    | Property.And fs->
      let rs=List.map(prove state)fs in
      if List.exists((=) (Some false))rs then Some false
      else if List.for_all((=) (Some true))rs then Some true else None
    | Property.Or fs->
      let rs=List.map(prove state)fs in
      if List.exists((=) (Some true))rs then Some true
      else if List.for_all((=) (Some false))rs then Some false else None
    | Property.EX f->
      let found=ref false in
      Colored_slots.iter_edges graph state (fun _ j->if prove j f=Some true then found:=true);
      if !found then Some true else None
    | Property.AX f->
      let refuted=ref false in
      Colored_slots.iter_edges graph state (fun _ j->if prove j f=Some false then refuted:=true);
      if !refuted then Some false else None
    | Property.EF f->if reachable(fun i->prove i f=Some true) then Some true else None
    | Property.AG f->if reachable(fun i->prove i f=Some false) then Some false else None
    | _->None in
  List.filter_map(fun (p:Property.t)->Option.map(fun answer->p.id,answer)(prove 0 p.formula))properties

let run ~start ~parsed ~check ?properties config (plan:Colored_slots.plan) =
  let symmetry=symmetry config plan in
  let inputs=if config.Config.exam="StateSpace" then [] else
      match properties with
      | Some path->Property.load path
      | None->Status.fail Invalid_input "--properties is required" in
  let identifiers=Petri.{
      places=Array.map(fun (p:Colored_slots.place)->{id=Colored_slots.place_id p;initial=Z.zero})(Colored_slots.places plan);
      transitions=Array.map(fun (e:Colored_slots.event)->Arcs.transition (Colored_slots.event_id e) [] [])(Colored_slots.events plan);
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
  let found=ref 0 and evidence=ref [] and focused=ref 0 in
  List.iter(fun (id,answer)->Progress.verdict (id,`Bool answer))proved;
  let record id answer method_ depth =
    Progress.verdict (id,`Bool answer);
    incr found;
    evidence:=`Assoc["id",`String id;"verdict",`Bool answer;
                     "method",`String method_;"depth",`Int depth]::!evidence;
    Progress.write "cardinality-witnesses.json" (`List(List.rev !evidence)) in
  let has_witnesses ()=`List(List.rev !evidence) in
  let witness_details ()=match witnesses with
    | None->[]
    | Some queries->["witnesses_found",`Int !found;"witness_targets",`Int(List.length queries);
                     "focused_markings",`Int !focused;"witnesses",has_witnesses();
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
      let observe,evaluate,open_targets=cardinality_observer plan queries ~proved ~record in
      ignore(observe "initial" 0 Colored_slots.initial);
      let now=Unix.gettimeofday() in
      let deadline=now+.max 0. (start+.config.timeout-.now)*.0.10 in
      let on_target name visited =
        focused:=visited;
        progress ~details:(("witness_goal",`String name)::details @ witness_details())
          "solve" (Some "focused_witness") in
      focused:=focus ~check ~deadline ~memory ?symmetry ~observe ~on_target (open_targets()) plan;
      let traversal=if open_targets()=[] then
          Colored_slots.{stored=0;deadlocks=0;rounds=0;complete=false}
        else
          let on_marking _ marking=observe "bfs" !current_round marking in
          Colored_slots.traverse ~check ~memory ?symmetry ~on_round ~on_discover ~on_marking plan in
      traversal,evaluate
    | None when inputs=[]->
      Colored_slots.traverse ~check ~memory ?symmetry ~on_round ~on_discover
        ~on_marking:(fun _ _->false) plan,(fun ()->[])
    | None->
      let early=ref [] in
      let on_checkpoint (graph:Colored_slots.graph) =
        if graph.rounds mod 8=0 then begin
          early:=prefix_verdicts ~check ~properties:inputs plan graph;
          List.iter(fun (id,value)->Progress.verdict (id,`Bool value)) !early;
          List.length !early=List.length inputs
        end else false in
      let graph=Colored_slots.explore ~check ~memory ?symmetry ~on_round ~on_discover ~on_checkpoint plan in
      let deadlocks=ref 0 in
      for i=0 to Array.length graph.markings-1 do
        if graph.edge_offsets.(i)=graph.edge_offsets.(i+1) then incr deadlocks
      done;
      let traversal=Colored_slots.{
          stored=Array.length graph.markings;
          deadlocks= !deadlocks;
          rounds=graph.rounds;complete=graph.complete} in
      traversal,(fun ()->if graph.complete then verdicts ~check ~properties:inputs plan graph
        else List.map(fun (p:Property.t)->p.id,`Bool(List.assoc p.id !early))inputs) in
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
