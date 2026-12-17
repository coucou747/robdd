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
          let threshold=match goal with
            | Property.Le(Property.Constant _,Property.Tokens [_])
            | Property.Neg(Property.Le(Property.Tokens [_],Property.Constant _))->true
            | _->false in
          match score Colored_slots.initial with
          | Some(lower,_) as initial when threshold || Z.gt lower Z.one->
            Some(threshold,initial,name,score,is_open)
          | _->None)targets
      |> List.stable_sort(fun (threshold_a,a,_,_,_) (threshold_b,b,_,_,_)->
        if threshold_a=threshold_b then Colored_witness.compare_score b a
        else Bool.compare threshold_b threshold_a)
    with Budget->[] in
  let rec visit remaining stored = function
    | []->stored
    | (_,_,name,score,is_open)::tail->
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

let graph_fireable (plan:Colored_slots.plan) (graph:Colored_slots.graph) =
  let events=Colored_slots.index (Array.to_list(Array.map Colored_slots.event_id (Colored_slots.events plan))) in
  let atoms=Hashtbl.create 32 in
  fun i ids->
    let templates,has_templates,bindings=match Hashtbl.find_opt atoms ids with
      | Some entry->entry
      | None->
        let templates,bindings=List.partition_map(fun id->
          match Hashtbl.find_opt events id with Some n->Either.Left n | None->Either.Right id)ids in
        let selected=Array.make (Array.length (Colored_slots.events plan)) false in
        List.iter(fun event->selected.(event)<-true)templates;
        let entry=selected,templates<>[],bindings in Hashtbl.add atoms ids entry;entry in
    let enabled=List.exists(fun id->
      Colored_slots.observation_enabled plan graph.markings.(i) id=Some true)bindings in
    if enabled then Some true else if not has_templates then Some false else
    let found=ref false in
    Colored_slots.iter_edges graph i (fun event _->if templates.(event) then found:=true);
    if !found || i<graph.expanded_count then Some !found else None

let verdicts ~check ?(on_answer=fun _ _->()) ~properties (plan:Colored_slots.plan) (graph:Colored_slots.graph) =
  let places=Colored_slots.index (Array.to_list(Array.map Colored_slots.place_id (Colored_slots.places plan))) in
  let fireable=graph_fireable plan graph in
  let lookup kind table id=match Hashtbl.find_opt table id with
    | Some i->i | None->Status.fail Invalid_input ("unknown "^kind^" "^id) in
  let atom i = function
    | Property.Fireable ids->Option.get(fireable i ids)
    | Property.Deadlock->graph.edge_offsets.(i)=graph.edge_offsets.(i+1)
    | Property.Le(left,right)->
      let tokens ids=List.fold_left(fun total id->
          let p=lookup "place" places id in Z.add total (Colored_slots.token_total plan graph.markings.(i) p))
          Z.zero ids in
      Z.leq (Property.eval_integer_with tokens left) (Property.eval_integer_with tokens right)
    | _->invalid_arg "colored atomic formula" in
  let evaluate=Explicit_ctl.make_csr ~check graph.edge_offsets graph.edge_targets ~atom in
  List.map(fun (p:Property.t)->
    let answer=(evaluate p.formula).(0) in
    on_answer p.id answer;
    Property_result.publish (p.id, `Bool answer)) properties

let prefix_verdicts ~check ?(abstract_bindings=Hashtbl.create 0) ~properties
    (plan:Colored_slots.plan) (graph:Colored_slots.graph) =
  let places=Colored_slots.index (Array.to_list(Array.map Colored_slots.place_id (Colored_slots.places plan))) in
  let observed=Colored_slots.index (Colored_slots.observation_ids plan) in
  let fireable=graph_fireable plan graph in
  let n=min 4096 (Array.length graph.markings) in
  let complete=Array.init n (fun i->i<graph.expanded_count) in
  let successors=Array.init n (fun i->
    check();
    let targets=ref [] in
    Colored_slots.iter_edges graph i (fun _ target->
      check();
      if target<n then targets:=target::!targets else complete.(i)<-false);
    !targets) in
  let atom i = function
    | Property.Fireable ids->
      let exact,abstract=List.partition_map(fun id->
        match if Hashtbl.mem observed id then None else Hashtbl.find_opt abstract_bindings id with
        | None->Either.Left id
        | Some template->Either.Right template)ids in
      (match fireable i exact with
       | Some false when List.exists(fun template->fireable i [template]<>Some false)abstract->None
       | value->value)
    | Property.Le(left,right)->
      let tokens ids=List.fold_left(fun total id->
        Z.add total (Colored_slots.token_total plan graph.markings.(i) (Hashtbl.find places id)))Z.zero ids in
      Some(Z.leq (Property.eval_integer_with tokens left) (Property.eval_integer_with tokens right))
    | Property.Deadlock->
      if graph.edge_offsets.(i)<graph.edge_offsets.(i+1) then Some false
      else if i<graph.expanded_count then Some true else None
    | _->invalid_arg "colored atomic formula" in
  let decide=Explicit_ctl.make_prefix ~check ~successors ~complete ~atom in
  List.filter_map(fun (p:Property.t)->Option.map(fun answer->p.id,answer)(decide p.formula))properties

let early_ctl ?(sample=true) ~start ~check ~progress ~on_answer config plan inputs =
  let proved=Hashtbl.create 16 and dead=Hashtbl.create 16 in
  let publish id answer =
    on_answer id answer;Progress.verdict(id,`Bool answer);Hashtbl.replace proved id answer in
  Early_proofs.within ~check ~start config (fun check deadline->
    let events=Colored_slots.events plan in
    let event_index=Colored_slots.index(Array.to_list(Array.map Colored_slots.event_id events)) in
    let places=Colored_slots.index(Array.to_list(Array.map Colored_slots.place_id (Colored_slots.places plan))) in
    let tokens marking=List.fold_left(fun n id->
      Z.add n (Colored_slots.token_total plan marking (Hashtbl.find places id)))Z.zero in
    let fireable ids=
      let events,bindings=List.partition_map(fun id->
        match Hashtbl.find_opt event_index id with
        | Some i->Either.Left events.(i) | None->Either.Right id)ids in
      let exception Enabled in
      fun marking->try
        if List.exists(fun id->Colored_slots.observation_enabled plan marking id=Some true)bindings then raise Enabled;
        List.iter(fun event->Colored_slots.each_successor ~check plan event marking (fun _->raise Enabled))events;
        false
      with Enabled->true in
    let compile=Property.concrete_predicate_with ~tokens ~fireable in
    let observe,done_=Early_proofs.observer ~check ~compile inputs
      ~publish:(fun id answer _->publish id answer) in
    if sample && not(done_()) then begin
      progress "properties" (Some "concrete_colored_witnesses");
      let now=Unix.gettimeofday() in
      let sampling_deadline=now+.(deadline-.now)*.0.7 in
      let sample_check ()=check();if Unix.gettimeofday()>=sampling_deadline then raise Early_proofs.Budget in
      let random=Random.State.make [|38455;1270|] in
      let rec walk depth m =
        sample_check();
        observe depth m [];
        if done_() then raise Early_proofs.Finished;
        if depth<400 then begin
          let count=ref 0 and selected=ref None in
          Colored_slots.each_marking_successor ~check:sample_check plan m (fun _ next->
            incr count;
            if Random.State.int random !count=0 then selected:=Some next);
          Option.iter (walk(depth+1)) !selected
        end in
      (try for _=1 to 128 do walk 0 Colored_slots.initial done with Early_proofs.Budget->())
    end;
    if config.reduction="structural" && Colored_slots.observation_ids plan=[] then begin
      let aggregate=Colored_invariants.aggregate plan in
      let net=Petri.{
        places=Array.map(fun (p:Petri_reduction.Net.place)->{id=p.id;initial=p.initial})aggregate.places;
        transitions=aggregate.transitions;metadata=[]} in
      let reduction=Reduction.analyze ~check net config in
      let bounds=Reduction.bounds reduction and certified=Reduction.certified reduction in
      Array.iter(fun (tr:Petri.transition)->
        check();
        if List.exists(fun (i,n)->certified.(i) && Z.gt n bounds.(i))tr.pre then
          Hashtbl.replace dead tr.id ()
      )net.transitions;
      let simplify=Property.simplify_reachable ~check net reduction in
      List.iter(fun (p:Property.t)->
        if not(Hashtbl.mem proved p.id) then
          match Early_proofs.target p.formula with
          | Some(goal,answer,_) when simplify goal=Property.False->publish p.id (not answer)
          | _->())inputs
    end);
  let removed id=Hashtbl.mem dead id in
  let rewrite=Property_optimization.rewrite ~check ~dead:removed ~constant:(fun _->None) in
  let pending=List.filter_map(fun (p:Property.t)->
    if Hashtbl.mem proved p.id then None else Some {p with formula=rewrite p.formula})inputs in
  let plan=if Hashtbl.length dead=0 then plan else Colored_slots.without_events plan removed in
  plan,pending,proved,Hashtbl.length dead

let run ~start ~parsed ~check ?properties ?inputs ?(on_answer=fun _ _->())
    ?(sample_ctl=true) ?(on_prefix=fun _ _->()) ?dead config (plan:Colored_slots.plan) =
  let inputs=if config.Config.exam="StateSpace" then [] else
      match inputs,properties with
      | Some inputs,_->inputs | None,Some path->Property.load path
      | None,None->Status.fail Invalid_input "--properties is required" in
  let identifiers=Petri.{
      places=Array.map(fun (p:Colored_slots.place)->{id=Colored_slots.place_id p;initial=Z.zero})(Colored_slots.places plan);
      transitions=Array.append
        (Array.map(fun (e:Colored_slots.event)->Arcs.transition (Colored_slots.event_id e) [] [])(Colored_slots.events plan))
        (Array.of_list(List.map(fun id->Arcs.transition id [] [])(Colored_slots.observation_ids plan)));
      metadata=[]} in
  let validate=Property.validator identifiers in
  List.iter(fun (p:Property.t)->validate p.formula)inputs;
  let progress=Progress.create ~started:start () in
  let original=inputs in
  let plan=Option.fold ~none:plan ~some:(Colored_slots.without_events plan)dead in
  let plan,inputs,early_answers,removed =
    if config.auto_strat && List.mem config.exam ["CTLCardinality";"CTLFireability"] then
      early_ctl ~sample:sample_ctl ~start ~check ~progress ~on_answer config plan inputs
    else plan,inputs,Hashtbl.create 0,0 in
  let symmetry=symmetry config plan in
  let witnesses=cardinality_witnesses config inputs in
  let choice=choice ~witnesses:(Option.is_some witnesses) config plan in
  Progress.write "auto-strategy-history.json" (`List[choice]);
  let details=["auto_strategy",choice;"proof",certificate plan;
    "early_dead_transitions",`Int removed] in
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
    | None when inputs=[] && original<>[]->
      Colored_slots.{stored=0;deadlocks=0;rounds=0;complete=false},(fun()->[])
    | None when inputs=[]->
      Colored_slots.traverse ~check ~memory ?symmetry ~on_round ~on_discover
        ~on_marking:(fun _ _->false) plan,(fun ()->[])
    | None->
      let answers=Hashtbl.create (List.length inputs) in
      let pending ()=List.filter(fun (p:Property.t)->not(Hashtbl.mem answers p.id))inputs in
      let publish id value =
        if not(Hashtbl.mem answers id) then begin
          Hashtbl.add answers id value;
          on_answer id value;
          Progress.verdict(id,`Bool value)
        end in
      let on_expansion=
        let targets=if config.auto_strat then List.filter(fun (p:Property.t)->
          Option.is_some(Early_proofs.target p.formula))inputs else [] in
        if targets=[] then None else
        let events=Colored_slots.index (Array.to_list(Array.map Colored_slots.event_id (Colored_slots.events plan))) in
        let places=Colored_slots.index (Array.to_list(Array.map Colored_slots.place_id (Colored_slots.places plan))) in
        let tokens marking=List.fold_left(fun n id->
          Z.add n (Colored_slots.token_total plan marking (Hashtbl.find places id)))Z.zero in
        let fireable ids =
          let templates,bindings=List.partition_map(fun id->
            match Hashtbl.find_opt events id with Some n->Either.Left n | None->Either.Right id)ids in
          fun (marking,edges)->List.exists(fun (event,_)->List.mem event templates)edges ||
            List.exists(fun id->Colored_slots.observation_enabled plan marking id=Some true)bindings in
        let compile=Property.concrete_predicate_with ~tokens:(fun (marking,_)->tokens marking) ~fireable in
        let observe,done_=Early_proofs.observer ~check ~compile targets
          ~publish:(fun id answer _->publish id answer) in
        Some(fun id marking edges->
          if id land 31=0 && not(done_()) then observe (if id=0 then 0 else 1) (marking,edges) [];
          Hashtbl.length answers=List.length inputs) in
      let on_checkpoint (graph:Colored_slots.graph) =
        if graph.rounds mod 8=0 then begin
          List.iter(fun (id,value)->publish id value)
            (prefix_verdicts ~check ~properties:(pending ()) plan graph);
          on_prefix plan graph;
          Hashtbl.length answers=List.length inputs
        end else false in
      let graph=Colored_slots.explore ~check ~memory ?symmetry ~on_round ~on_discover
          ?on_expansion ~checkpoint_limit:4096 ~on_checkpoint plan in
      let deadlocks=ref 0 in
      for i=0 to graph.expanded_count-1 do
        if graph.edge_offsets.(i)=graph.edge_offsets.(i+1) then incr deadlocks
      done;
      let traversal=Colored_slots.{
          stored=Array.length graph.markings;
          deadlocks= !deadlocks;
          rounds=graph.rounds;complete=graph.complete} in
      traversal,(fun ()->
      if graph.complete then begin
        let remaining=pending () in
        if remaining<>[] then ignore(verdicts ~check ~on_answer:publish ~properties:remaining plan graph);
        on_prefix plan graph;
      end;
      List.map(fun (p:Property.t)->p.id,`Bool(Hashtbl.find answers p.id))inputs) in
  let solved=Unix.gettimeofday() in
  let measurements=("stored_markings",`Int traversal.stored)::witness_details() in
  progress ~details:(details @ measurements) "properties" None;
  let computed=evaluate() in
  let verdicts=List.map(fun (p:Property.t)->
    match Hashtbl.find_opt early_answers p.id with
    | Some answer->p.id,`Bool answer
    | None->p.id,List.assoc p.id computed)original in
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

let unfolded_ctl_queries ~check plan unfolding properties =
  let event_names=Array.map Colored_slots.event_id (Colored_slots.events plan) in
  let names=Colored_slots.index (Array.to_list event_names) in
  let aliases=Hashtbl.create 32 in
  let next=ref 0 in
  let alias id binding =
    match Hashtbl.find_opt aliases id with
    | Some entry->entry
    | None->
      let rec fresh ()=
        incr next;
        let name="__mcc_binding_"^string_of_int !next in
        if Hashtbl.mem names name then fresh () else name in
      let entry=fresh (),binding in
      Hashtbl.add aliases id entry;entry in
  let exception Unsupported_observation in
  try Some(List.map(fun (p:Property.t)->
    let observed=Hashtbl.create 8 in
    let atom = function
      | Property.Fireable ids->
        let groups=Hashtbl.create 8 in
        List.iter(fun id->
          check();
          match Colored_slots.lookup_binding unfolding id with
          | None->raise Unsupported_observation
          | Some binding->
            let t=Colored_slots.binding_template binding in
            let previous=Option.value ~default:[] (Hashtbl.find_opt groups t) in
            Hashtbl.replace groups t ((id,binding)::previous))
          (List.sort_uniq String.compare ids);
        let labels=Hashtbl.to_seq groups |>List.of_seq |>List.sort compare
          |>List.concat_map(fun (t,bindings)->
            if List.length bindings=Colored_slots.binding_count unfolding t then [event_names.(t)]
            else List.map(fun (id,binding)->
              let name,binding=alias id binding in
              Hashtbl.replace observed name binding;name)bindings) in
        Property.Fireable labels
      | (Property.Deadlock | Property.True | Property.False) as formula->formula
      | _->raise Unsupported_observation in
    let formula=Property.simplify_ctl ~check atom p.formula in
    let used=Hashtbl.to_seq observed |>List.of_seq in
    {p with formula},used)properties)
  with Unsupported_observation->None

let run_unfolded_ctl ~start ~check config plan queries =
  let results=Hashtbl.create (List.length queries) in
  let original=Hashtbl.create (List.length queries) in
  List.iter(fun ((p:Property.t),_)->Hashtbl.add original p.id p.formula)queries;
  let absent=Hashtbl.create 32 and dead=Hashtbl.create 32 in
  let record id answer =
    match Hashtbl.find_opt results id with
    | Some previous when previous=answer->()
    | Some _->Status.fail Internal_error ("conflicting colored CTL verdict for "^id)
    | None->
      Hashtbl.add results id answer;
      Progress.verdict(id,`Bool answer);
      match Early_proofs.target (Hashtbl.find original id) with
      | Some(goal,witness_answer,false) when answer<>witness_answer->
        Property_optimization.absent_parts (fun fact->
          Hashtbl.replace absent fact ();
          match fact with
          | Property.Fireable ids->List.iter(fun id->Hashtbl.replace dead id ())ids
          | _->())goal
      | _->() in
  let published=ref [] in
  let base=Config.memory_bytes config.Config.memory in
  let deadline=start+.config.timeout in
  let event_names=Array.map Colored_slots.event_id (Colored_slots.events plan) in
  let all_observations=List.concat_map snd queries |> List.sort_uniq (fun (a,_) (b,_)->String.compare a b) in
  let abstract_bindings=Hashtbl.create (List.length all_observations) in
  List.iter(fun (id,binding)->
    Hashtbl.add abstract_bindings id event_names.(Colored_slots.binding_template binding))all_observations;
  let progress=Progress.create ~started:start () in
  let dead_from_complete_graph current (graph:Colored_slots.graph) check_group =
    let enabled=Array.make (Array.length (Colored_slots.events current)) false in
    let remaining=ref (Array.length enabled) and edge=ref 0 in
    while !remaining>0 && !edge<Array.length graph.edge_events do
      if !edge land 4095=0 then check_group();
      let event=graph.edge_events.(!edge) in
      if not enabled.(event) then begin enabled.(event)<-true;decr remaining end;
      incr edge
    done;
    Array.iteri(fun event active->
      if not active then Hashtbl.replace dead (Colored_slots.event_id (Colored_slots.events current).(event)) ())enabled in
  let rec observed_transitions used = function
    | Property.Fireable ids->List.iter(fun id->Hashtbl.replace used id ())ids
    | Neg f | EX f | AX f | EF f | AF f | EG f | AG f->observed_transitions used f
    | And fs | Or fs->List.iter (observed_transitions used)fs
    | EU(a,b) | AU(a,b)->observed_transitions used a;observed_transitions used b
    | _->() in
  let pending queries =
    let rewrite=Property_optimization.rewrite ~check ~dead:(Hashtbl.mem dead)
      ~absent:(Hashtbl.mem absent) ~constant:(fun _->None) in
    List.filter_map(fun ((p:Property.t),labels)->
      if Hashtbl.mem results p.id then None else
      match rewrite p.formula with
      | Property.True->record p.id true;None
      | Property.False->record p.id false;None
      | formula->
        let used=Hashtbl.create (List.length labels) in
        if labels<>[] then observed_transitions used formula;
        Some({p with formula},List.filter(fun (id,_)->Hashtbl.mem used id)labels))queries in
  let run_group ~coarse group budget =
    let now=Unix.gettimeofday() in
    let until=min deadline (now+.budget) in
    let check_group ()=check();if Unix.gettimeofday()>=until then Status.fail Timeout "color quotient slice ended" in
    let observed=List.concat_map snd group |> List.sort_uniq (fun (a,_) (b,_)->String.compare a b) in
    let selected=Colored_slots.with_binding_observations plan observed in
    let inputs=List.map fst group in
    let ids=List.map(fun (p:Property.t)->`String p.id)inputs in
    let config={config with timeout=budget;memory=string_of_int(base/4*3)} in
    (* A coarse orbit can rule out a named binding if its entire template is
       disabled. Its enabled templates give unknown values for such bindings. *)
    let on_prefix current (graph:Colored_slots.graph) =
      if graph.complete then dead_from_complete_graph current graph check_group;
      if coarse && all_observations<>[] then begin
        let remaining=List.filter_map(fun ((p:Property.t),labels)->
          if Hashtbl.mem results p.id || labels=[] then None else Some p)queries in
        if remaining<>[] then
          List.iter(fun (id,answer)->record id answer)
            (prefix_verdicts ~check:check_group ~abstract_bindings ~properties:remaining current graph)
      end in
    let status=
      try
        ignore(run ~start:now ~parsed:now ~check:check_group ~inputs ~on_answer:record
          ~sample_ctl:(all_observations=[]) ~on_prefix ~dead:(Hashtbl.mem dead) config selected);
        "complete"
      with
      | Status.Error(Status.Timeout,_)->"timeout"
      | Status.Error(Status.Out_of_memory,_) | Out_of_memory->Gc.full_major();"memory" in
    published:=`Assoc["properties",`List ids;"named_bindings",`Int(List.length observed);
      "status",`String status;"seconds",`Float(Unix.gettimeofday()-.now)]::!published;
    Progress.write "paired-colored-ctl.json" (`List(List.rev !published)) in
  if all_observations<>[] then begin
    progress ~details:["properties",`Int(List.length queries)] "properties" (Some "shared_colored_witnesses");
    let scoped=Colored_slots.with_binding_observations plan all_observations in
    ignore(early_ctl ~start ~check ~progress ~on_answer:record config scoped (List.map fst queries))
  end;
  let footprint (_,labels) =
    List.concat_map(fun (_,binding)->Colored_slots.binding_colors plan binding)labels
    |>List.sort_uniq compare in
  let remaining=ref queries in
  let rec explore () =
    let available=deadline-.Unix.gettimeofday() in
    if available>0.01 then begin
      remaining:=pending !remaining;
      match !remaining with
      | []->()
      | first::_->
        let key=if List.exists(fun q->footprint q=[]) !remaining then [] else footprint first in
        let group,rest=List.partition(fun q->List.for_all(fun color->List.mem color key)(footprint q)) !remaining in
        remaining:=rest;
        let weight group=sqrt(float_of_int(List.length group)) in
        let counts=Hashtbl.create 8 in
        List.iter(fun q->
          let key=footprint q in
          Hashtbl.replace counts key (1+Option.value ~default:0 (Hashtbl.find_opt counts key)))rest;
        let total=Hashtbl.fold(fun _ n total->total+.sqrt(float_of_int n))counts (weight group) in
        let ids=List.map(fun ((p:Property.t),_)->p.id)group in
        let previously_attempted=List.filter(fun ((p:Property.t),_)->
          not(List.mem p.id ids) && not(List.exists(fun ((q:Property.t),_)->p.id=q.id)rest))queries
          |>pending
          |>List.filter(fun q->List.for_all(fun color->List.mem color key)(footprint q)) in
        run_group ~coarse:(key=[])
          (group@previously_attempted) (available*.weight group/.total);
        explore ()
    end in
  explore ();
  if Unix.gettimeofday()<deadline then ignore(pending queries);
  if Hashtbl.length results<>List.length queries then
    Status.fail Timeout "verified colored CTL quotient left open formulas";
  let verdicts=List.map(fun ((p:Property.t),_)->p.id,`Bool(Hashtbl.find results p.id))queries in
  Colored_input.property_result ~start "verified_unfolding_color_quotient" verdicts
