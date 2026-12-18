open Property

exception Budget
exception Finished

let within ~check ~start (config:Config.t) run =
  let now=Unix.gettimeofday() in
  let seconds=min 30. (max 0. (start+.config.timeout-.now)*.0.05) in
  let deadline=now+.seconds in
  let check_probe () =
    check();
    if Unix.gettimeofday()>=deadline then raise Budget in
  try check_probe();run check_probe deadline
  with Budget | Finished | Planner_budget.Exhausted -> ()

(* Sample real firings. Track the enabled set incrementally, and keep only
   the current walk. The endpoint must be checked before declaring a lasso. *)
let walks ~check ?lasso_depth ?(samples=512) ?(seed=38455) ?prefer (net:Petri.t) ~observe ~deadlock ~lasso =
  let events=net.transitions and initial=Petri.initial net in
  let lassos=Option.is_some lasso_depth in
  let readers=Array.make (Array.length initial) [] in
  Array.iteri(fun event (tr:Petri.transition)->
    check();List.iter(fun (p,_)->readers.(p)<-event::readers.(p))tr.pre)events;
  let enabled=Array.make (Array.length events) 0 in
  let positions=Array.make (Array.length events) (-1) and size=ref 0 in
  let refresh marking event =
    let i=positions.(event) in
    if Petri.enabled events.(event) marking then begin
      if i<0 then begin
        positions.(event)<- !size; enabled.(!size)<-event; incr size
      end
    end else if i>=0 then begin
      decr size;
      let moved=enabled.(!size) in
      enabled.(i)<-moved; positions.(moved)<-i; positions.(event)<- -1
    end in
  let random=Random.State.make [|seed;1270|] in
  let history=Hashtbl.create 401 in
  for sample=0 to samples-1 do
    check();
    Array.fill positions 0 (Array.length events) (-1);
    size:=0;
    Array.iteri(fun event _->check();refresh initial event)events;
    Hashtbl.clear history;
    let limit=if sample<128 then 400 else 800 in
    let limit=Option.fold ~none:limit ~some:(min limit)lasso_depth in
    let rec play depth marking path markings =
      check();
      observe depth marking path;
      if !size=0 then begin
        if Array.exists(fun tr->check();Petri.enabled tr marking)events then
          Status.fail Internal_error "concrete walk missed an enabled transition";
        deadlock path;
        if lassos then lasso path (Array.of_list(List.rev(marking::markings))) depth
      end else begin
        let repeated=if lassos then Hashtbl.find_opt history marking else None in
        match repeated with
        | Some loop->lasso path (Array.of_list(List.rev markings)) loop
        | None when depth<limit->
          if lassos then Hashtbl.add history marking depth;
          let ordinary=enabled.(Random.State.int random !size) in
          let event=match prefer with
            | None->ordinary
            | Some prefers->
              let rec choose remaining =
                let event=enabled.(Random.State.int random !size) in
                if prefers events.(event) marking then event
                else if remaining=0 then ordinary else choose (remaining-1) in
              choose 15 in
          let tr=events.(event) in
          if not(Petri.enabled tr marking) then
            Status.fail Internal_error "concrete walk selected a disabled transition";
          let next=Petri.fire tr marking in
          List.iter(fun (p,_)->List.iter (refresh next) readers.(p))tr.delta;
          play (depth+1) next (tr.id::path) (if lassos then marking::markings else [])
        | None->()
      end in
    play 0 initial [] []
  done

let ctl_lassos ~check ~deadline (net:Petri.t) (properties:Property.t list) publish =
  let rec goals acc = function
    | EG predicate when marking_predicate predicate->predicate::acc
    | Neg f->goals acc f
    | And fs | Or fs->List.fold_left goals acc fs
    | _->acc in
  let rec size = function
    | Neg f->1+size f
    | And fs | Or fs->List.fold_left(fun n f->n+size f)1 fs
    | _->1 in
  let targets=List.fold_left(fun xs (p:Property.t)->goals xs p.formula)[] properties
    |> List.sort_uniq compare
    |> List.stable_sort (fun a b->Int.compare (size a) (size b)) in
  let known=Hashtbl.create 8 in
  let initial=Petri.initial net in
  let transitions=Array.copy net.transitions in
  Array.sort(fun (a:Petri.transition) b->String.compare a.id b.id)transitions;
  let key marking =
    let tokens=ref [] in
    Array.iteri(fun i n->if Z.sign n<>0 then tokens:=(i,n)::!tokens)marking;
    !tokens in
  let find ~check holds =
    let exception Found of Petri.transition list * int in
    let expense=ref 0 in
    let attempt limit =
      let active=Hashtbl.create limit and visited=Hashtbl.create 128 in
      let rec explore remaining depth marking path =
        check();
        let k=key marking in
        match Hashtbl.find_opt active k with
        | Some loop->raise(Found(List.rev path,loop))
        | None->
          if remaining>0 && !expense<20_000 &&
            Option.value ~default:0 (Hashtbl.find_opt visited k)<remaining then begin
            incr expense;Hashtbl.add active k depth;
            Array.iter(fun tr->
              check();
              if Petri.enabled tr marking then begin
                let next=Petri.fire tr marking in
                if holds next then explore (remaining-1) (depth+1) next (tr::path)
              end)transitions;
            Hashtbl.remove active k;Hashtbl.replace visited k remaining
          end in
      explore limit 0 initial [] in
    if not(holds initial) then None else
    try List.iter attempt [16;64;128];None with Found(path,loop)->
      let start=ref initial and final=ref initial in
      List.iteri(fun i tr->
        check();
        if i=loop then start:= !final;
        if not(Petri.enabled tr !final) then Status.fail Internal_error "invalid CTL lasso firing";
        final:=Petri.fire tr !final;
        if not(holds !final) then Status.fail Internal_error "invalid CTL lasso label")path;
      if loop>=List.length path || !final<> !start then Status.fail Internal_error "invalid CTL lasso cycle";
      Some(List.map(fun (tr:Petri.transition)->tr.id)path,loop) in
  let rec evaluate = function
    | True->Some(true,[]) | False->Some(false,[])
    | EG predicate->Option.map(fun proof->true,[proof]) (Hashtbl.find_opt known predicate)
    | Neg f->Option.map(fun (value,proof)->not value,proof)(evaluate f)
    | And fs->combine ~absorbing:false fs
    | Or fs->combine ~absorbing:true fs
    | _->None
  and combine ~absorbing fs =
    let values=List.map evaluate fs in
    match List.find_map(function Some(value,proof) when value=absorbing->Some proof | _->None)values with
    | Some proof->Some(absorbing,proof)
    | None when List.mem None values->None
    | None->Some(not absorbing,List.concat_map(fun v->snd(Option.get v))values) in
  List.iteri(fun i predicate->
    let now=Unix.gettimeofday() in
    let until=min deadline (now+.max 0.5 ((deadline-.now)/.float(List.length targets-i))) in
    let check_local ()=check();if Unix.gettimeofday()>=until then raise Budget in
    let proof=try find ~check:check_local (concrete_predicate ~check:check_local net predicate)
      with Budget->None in
    Option.iter(fun proof->
      Hashtbl.replace known predicate proof;
      List.iter(fun (p:Property.t)->Option.iter(fun (answer,proofs)->publish p.id answer proofs)
        (evaluate p.formula))properties)proof)targets

let stable_changes ~check ~deadline (net:Petri.t) config =
  let lookup=Property.transition_lookup net in
  let changed=Array.make (Array.length net.places) false in
  let remaining=ref (Array.length changed) and evidence=ref [] in
  let prefer (tr:Petri.transition) _=List.exists(fun (p,_)->not changed.(p))tr.delta in
  let exception Proved in
  let observe _ _ path=match path with
    | []->()
    | event::_->
      let places=List.filter_map(fun (p,_)->
        if changed.(p) then None else begin
          changed.(p)<-true;decr remaining;
          Some(`String net.places.(p).id)
        end)(lookup event).Petri.delta in
      if places<>[] then
        evidence:=`Assoc["places",`List places;
          "firings",`List(List.rev_map(fun id->`String id)path)]::!evidence;
      if !remaining=0 then raise Proved in
  if !remaining=0 then Some [] else
  try
    let now=Unix.gettimeofday() in
    let sampling=now+.(deadline-.now)*.0.6 in
    let check_sample ()=check();if Unix.gettimeofday()>=sampling then raise Budget in
    (try walks ~check:check_sample ~samples:256 ~prefer net ~observe ~deadlock:ignore ~lasso:(fun _ _ _->())
     with Budget->());
    if !remaining<=32 then begin
      let reduction=Reduction.analyze ~check net config in
      let disabled=Reduction.disabled_transitions reduction and initial=Petri.initial net in
      let now=Unix.gettimeofday() in
      let budget=Planner_budget.{started=now;seconds=max 0. (deadline-.now)} in
      let cover=Explicit.create_coverability_search ~check ~budget net ~disabled ~initial
        ~certified:(Reduction.certified reduction) ~bounds:(Reduction.bounds reduction)
        (Reduction.reachable_sums reduction) ~cache_terms:4096 in
      let writers=Array.to_list(Array.mapi(fun i event->i,event)net.transitions)
        |> List.filter(fun (i,event)->not disabled.(i) && prefer event initial) in
      List.take 128 writers |> List.iter(fun (_,event)->
        check();
        if prefer event initial then
          match cover ~deadline:(min deadline (Unix.gettimeofday()+.0.15)) event.pre with
          | Explicit.Covered path->
            let marking=Explicit.replay_coverability ~check net initial event.pre path in
            let trace=event.id::List.rev_map(fun i->net.transitions.(i).id)path in
            observe (List.length trace) (Petri.fire event marking) trace
          | Explicit.Uncoverable | Explicit.Incomplete->())
    end;
    None
  with Proved->Some(List.rev !evidence)
     | Planner_budget.Exhausted->None

let directed_deadlock ~check (net:Petri.t) =
  let readers=Array.make (Array.length net.places) [] in
  Array.iteri(fun i (tr:Petri.transition)->
    check();List.iter(fun (p,_)->readers.(p)<-i::readers.(p))tr.pre)net.transitions;
  let stamps=Array.make (Array.length net.transitions) 0 and stamp=ref 0 in
  let scratch=Petri.initial net and current=ref None in
  let prefer (tr:Petri.transition) marking =
    check();
    if not(Option.fold ~none:false ~some:(fun m->m==marking) !current) then begin
      current:=Some marking;
      Array.blit marking 0 scratch 0 (Array.length marking)
    end;
    incr stamp;
    List.iter(fun (p,d)->scratch.(p)<-Z.add scratch.(p) d)tr.delta;
    let change=List.fold_left(fun change (p,_)->
      List.fold_left(fun change i->
        if stamps.(i)= !stamp then change else begin
          stamps.(i)<- !stamp;
          let event=net.transitions.(i) in
          change+Bool.to_int(Petri.enabled event scratch)-Bool.to_int(Petri.enabled event marking)
        end)change readers.(p))0 tr.delta in
    List.iter(fun (p,_)->scratch.(p)<-marking.(p))tr.delta;
    change<0 in
  let exception Found of string list in
  try walks ~check ~samples:128 ~prefer net ~observe:(fun _ _ _->())
      ~deadlock:(fun reversed->raise(Found(List.rev reversed))) ~lasso:(fun _ _ _->());None
  with Found path->
    let lookup=Property.transition_lookup net in
    let markings=List.fold_left(fun markings id->
      check();Petri.fire (lookup id) (List.hd markings)::markings)[Petri.initial net]path in
    Some(path,List.rev markings)

let ctl_prefix ~check ~deadline (net:Petri.t) =
  let capacity=max 1 (min 1024 (131_072/max 1 (Array.length net.places))) in
  let initial=Petri.initial net in
  let markings=Array.make capacity initial and successors=Array.make capacity []
  and complete=Array.make capacity false in
  let seen=Hashtbl.create capacity and pending=Queue.create () in
  let add marking =
    match Hashtbl.find_opt seen marking with
    | Some id->Some id
    | None->
      let id=Hashtbl.length seen in
      if id>=capacity then None else begin
        Hashtbl.add seen marking id;markings.(id)<-marking;Queue.add id pending;Some id
      end in
  ignore(add initial);
  let exception Prefix_budget in
  (try while not(Queue.is_empty pending) do
     let state=Queue.take pending in
     let marking=markings.(state) and closed=ref true in
     Array.iter(fun tr->
       check();
       if Unix.gettimeofday()>=deadline then raise Prefix_budget;
       if Petri.enabled tr marking then
         match add(Petri.fire tr marking) with
         | Some target->successors.(state)<-target::successors.(state)
         | None->closed:=false)net.transitions;
     complete.(state)<- !closed
   done with Prefix_budget->());
  let n=Hashtbl.length seen in
  let compile=Property.concrete_predicate ~check net in
  let predicates=Hashtbl.create 16 in
  let atom i formula =
    let holds=match Hashtbl.find_opt predicates formula with
      | Some holds->holds
      | None->
        let holds=match formula with
          | Property.Deadlock->fun marking->not(Array.exists(fun tr->check();Petri.enabled tr marking)net.transitions)
          | _->compile formula in
        Hashtbl.add predicates formula holds;holds in
    Some(holds markings.(i)) in
  Explicit_ctl.make_prefix ~check ~successors:(Array.sub successors 0 n)
    ~complete:(Array.sub complete 0 n) ~atom

(* [step] requires a genuine firing between the initial marking and the
   witness. In the other direction, a globally impossible target refutes
   the request regardless of the initial marking's outgoing firings. *)
let target formula =
  let rec request step = function
    | EF f when marking_predicate f->Some(f,true,step)
    | AG f when not step && marking_predicate f->
      Some(Neg f,false,false)
    | EX(EF _ as f) when not step->request true f
    | Neg f when not step->Option.map(fun (goal,answer,step)->goal,not answer,step)(request false f)
    | _->None in
  request false formula

(* Distance to a Boolean fireability goal. Score how many tokens are
   missing from guards, or would have to move to disable a guard. This
   only guides choices among actual enabled firings. *)
let fireability_preference ~check net =
  let transition=Property.transition_lookup net in
  let scratch=Petri.initial net in
  let cap n=Z.to_int(Z.max Z.zero (Z.min (Z.of_int 32) n)) in
  let add a b=min 64 (a+b) in
  let combine op initial evaluate formulas =
    let scores=List.map evaluate formulas in
    fun marking->List.fold_left(fun n score->op n (score marking))initial scores in
  let rec score positive = function
    | True->fun _->if positive then 0 else 64
    | False->fun _->if positive then 64 else 0
    | Neg f->score (not positive) f
    | And fs when positive->combine add 0 (score true) fs
    | Or fs when not positive->combine add 0 (score false) fs
    | And fs | Or fs->combine min 64 (score positive) fs
    | Fireable ids->
      let guards=List.map(fun id->(transition id).Petri.pre)ids in
      if positive then fun marking->
        List.fold_left(fun best guard->
          min best (List.fold_left(fun n (p,needed)->add n (cap(Z.sub needed marking.(p))))0 guard))
          64 guards
      else fun marking->
        List.fold_left(fun total guard->
          add total (List.fold_left(fun n (p,needed)->
            min n (cap(Z.succ(Z.sub marking.(p) needed))))64 guard))
          0 guards
    | _->invalid_arg "expected fireability predicate" in
  fun goal->
    let distance=score true goal in
    let previous=ref None and base=ref 0 in
    fun (tr:Petri.transition) marking->
      check();
      if not(Option.fold ~none:false ~some:(fun m->m==marking) !previous) then begin
        previous:=Some marking;
        Array.blit marking 0 scratch 0 (Array.length scratch);
        base:=distance marking
      end;
      List.iter(fun (p,delta)->scratch.(p)<-Z.add scratch.(p) delta)tr.delta;
      let improvement=distance scratch < !base in
      List.iter(fun (p,_)->scratch.(p)<-marking.(p))tr.delta;
      improvement

(* A partial answer is monotone: only combine certified values. In particular
   conjunctions of existential CTL subformulas may use different paths. *)
let combine_answers decisive values =
  if List.mem (Some decisive) values then Some decisive
  else if List.mem None values then None
  else Some(not decisive)

let observer ~check ~compile ~publish properties =
  let locals=Hashtbl.create 32 and proofs=Hashtbl.create 32 in
  let rec local f =
    match Hashtbl.find_opt locals f with
    | Some rule->rule
    | None->
      let rule=match f with
        | True | False | Fireable _ | Le _->
          let holds=compile f in fun marking->Some(holds marking)
        | Neg child->let rule=local child in fun marking->Option.map not (rule marking)
        | And children->local_boolean false children
        | Or children->local_boolean true children
        | EF child | AF child->
          let rule=local child in fun marking->if rule marking=Some true then Some true else None
        | AG child | EG child->
          let rule=local child in fun marking->if rule marking=Some false then Some false else None
        | EU(left,right) | AU(left,right)->
          let left=local left and right=local right in
          (fun marking->match right marking with
           | Some true->Some true
           | Some false when left marking=Some false->Some false
           | _->None)
        | Deadlock | EX _ | AX _->fun _->None in
      Hashtbl.add locals f rule;rule
  and local_boolean decisive children =
    let rules=List.map local children in
    fun marking->combine_answers decisive (List.map(fun rule->rule marking)rules) in
  let rec root f =
    match Hashtbl.find_opt proofs f with
    | Some rule->rule
    | None->
      let check_at_marking=local f in
      let update=match f with
        | Neg child->
          let rule=root child in fun depth marking->Option.map not (rule depth marking)
        | And children->root_boolean false children
        | Or children->root_boolean true children
        | EF child | EX(EF child)->
          let needs_step=match f with EX _->true | _->false in
          let rule=local child in
          fun depth marking->
            if (not needs_step || depth>0) && rule marking=Some true then Some true else None
        | AG child->
          let rule=local child in
          fun _ marking->if rule marking=Some false then Some false else None
        | _->fun _ _->None in
      let certified=ref None in
      let rule depth marking =
        match !certified with
        | Some _ as verdict->verdict
        | None->
          let verdict=if depth=0 then match check_at_marking marking with
            | Some _ as verdict->verdict
            | None->update depth marking
          else update depth marking in
          certified:=verdict;verdict in
      Hashtbl.add proofs f rule;rule
  and root_boolean decisive children =
    let rules=List.map root children in
    fun depth marking->combine_answers decisive (List.map(fun rule->rule depth marking)rules) in
  let pending=ref(List.map(fun (p:Property.t)->p.id,root p.formula)properties) in
  let observe depth marking path =
    pending:=List.filter(fun (id,rule)->
      check();
      match rule depth marking with
      | Some answer->publish id answer path;false
      | None->true)!pending in
  observe,(fun()-> !pending=[])

let total_bound ~check (net:Petri.t) =
  let initial=Petri.initial net in
  let replenished=Array.make (Array.length initial) false in
  Array.iter(fun (tr:Petri.transition)->
    check();List.iter(fun (p,d)->if Z.sign d>0 then replenished.(p)<-true)tr.delta
  )net.transitions;
  let exception Unbounded in
  try Some(Array.fold_left(fun total (tr:Petri.transition)->
    check();
    let delta=List.fold_left(fun sum (_,d)->Z.add sum d)Z.zero tr.delta in
    if Z.sign delta<=0 then total else
    let limit=List.fold_left(fun cap (p,d)->
      if Z.sign d>=0 || replenished.(p) then cap
      else
        let count=Z.div initial.(p) (Z.neg d) in
        Some(Option.fold ~none:count ~some:(Z.min count)cap)
    )None tr.delta in
    match limit with
    | None->raise Unbounded
    | Some count->Z.add total (Z.mul count delta)
  )(Array.fold_left Z.add Z.zero initial)net.transitions)
  with Unbounded->None

let group_targets ~live (net:Petri.t) = function
  | None->Some(Array.to_list(Array.map(fun (tr:Petri.transition)->[tr.id])net.transitions))
  | Some formula->
    let rec collect acc = function
      | True->Some acc
      | And fs->List.fold_left(fun acc f->Option.bind acc(fun acc->collect acc f))(Some acc)fs
      | EF(Fireable ids) when not live->Some(ids::acc)
      | AG(EF(Fireable ids)) when live->Some(ids::acc)
      | _->None in
    collect [] formula

let global_exam ~check ~deadline (net:Petri.t) (config:Config.t) generic_formula publish =
  match group_targets ~live:(config.exam="Liveness") net generic_formula with
  | None->()
  | Some groups->
    let path_json path=`List(List.rev_map(fun id->`String id)path) in
    let prove answer method_ evidence = publish answer method_ evidence;raise Finished in
    if config.exam="Liveness" then Option.iter(fun total->
      let transition=Property.transition_lookup net in
      List.iter(List.iter(fun id->check();ignore(transition id)))groups;
      let answer=groups=[] || (Z.sign total>0 && List.for_all((<>)[])groups) in
      prove answer "connected_unit_transfer_liveness" [
        "conserved_tokens",`String(Z.to_string total);
        "places",`Int(Array.length net.places);
        "transitions",`Int(Array.length net.transitions)]) (Petri.connected_unit_transfers ~check net);
    match config.exam with
    | "Liveness" when groups<>[]->
      walks ~check net ~observe:(fun _ _ _->())
        ~deadlock:(fun path->prove false "reachable_deadlock" ["transitions",path_json path]) ~lasso:(fun _ _ _->())
    | "QuasiLiveness"->
      let pending=ref(List.map(fun ids->ids,Property.concrete_predicate net (Fireable ids))groups) in
      if List.exists((=)[])groups then prove false "empty_transition_group" [];
      let evidence=ref [] in
      let now=Unix.gettimeofday() in
      let sampling_deadline=now+.(deadline-.now)*.0.6 in
      (try walks ~check:(fun()->check();if Unix.gettimeofday()>=sampling_deadline then raise Budget)
         net ~observe:(fun _ marking path->
           pending:=List.filter(fun (ids,holds)->
             check();
             if holds marking then begin
               let group=`List(List.map(fun id->`String id)ids) in
               evidence:=`Assoc["group",group;"transitions",path_json path]::!evidence;
               false
             end else true)!pending;
           if !pending=[] then prove true "reachable_transition_groups" ["witnesses",`List(List.rev !evidence)])
         ~deadlock:(fun _->()) ~lasso:(fun _ _ _->())
       with Budget->());
      if !pending<>[] then begin
        let reduction=Reduction.analyze ~check net config in
        let simplify=Property.simplify_reachable ~check net reduction in
        if List.exists(fun (ids,_)->simplify(EF(Fireable ids))=False)!pending then
          prove false "unreachable_transition_group" []
      end
    | _->()

let rec ltl_constant simplify = function
  | Neg f->Option.map not (ltl_constant simplify f)
  | And fs->ltl_boolean simplify false fs
  | Or fs->ltl_boolean simplify true fs
  | AX f | AF f | AG f->ltl_constant simplify f
  | AU(_,right)->ltl_constant simplify right
  | f->match simplify f with True->Some true | False->Some false | _->None
and ltl_boolean simplify decisive formulas =
  let values=List.map(ltl_constant simplify)formulas in
  if List.mem (Some decisive) values then Some decisive
  else if List.mem None values then None
  else Some(not decisive)

let ltl_holds_with ~check ~atom n loop formula =
  let successor i=if i+1<n then i+1 else loop in
  let close found allowed =
    let queue=Queue.create() in
    Array.iteri(fun i yes->if yes then Queue.push i queue)found;
    let add i =
      if not found.(i) && allowed i then (found.(i)<-true;Queue.push i queue) in
    while not(Queue.is_empty queue) do
      check();
      let i=Queue.pop queue in
      if i>0 then add (i-1);
      if i=loop then add (n-1)
    done;
    found in
  let rec evaluate f =
    check();
    match f with
    | Neg f->Array.map not (evaluate f)
    | And fs->combine (&&) true fs
    | Or fs->combine (||) false fs
    | AX f->let values=evaluate f in Array.init n (fun i->values.(successor i))
    | AF f->close (evaluate f) (fun _->true)
    | AG f->Array.map not (close (Array.map not (evaluate f)) (fun _->true))
    | AU(before,reach)->
      let before=evaluate before in close (evaluate reach) (fun i->before.(i))
    | f->Array.init n (fun i->check();atom f i)
  and combine op identity fs =
    List.fold_left(fun values f->Array.map2 op values (evaluate f))(Array.make n identity)fs in
  (evaluate formula).(0)

let ltl_holds ~check (net:Petri.t) markings loop formula =
  let concrete=Property.concrete_predicate net in
  let atom f=match f with
    | Deadlock->fun i->not(Array.exists(fun tr->check();Petri.enabled tr markings.(i))net.transitions)
    | _->let holds=concrete f in fun i->holds markings.(i) in
  let cache=Hashtbl.create 8 in
  ltl_holds_with ~check ~atom:(fun f i->
    let holds=match Hashtbl.find_opt cache f with
      | Some holds->holds
      | None->let holds=atom f in Hashtbl.add cache f holds;holds in
    holds i) (Array.length markings) loop formula

(* A nonincreasing nonnegative sum stays empty once it reaches zero.
   Monotone signed expressions also preserve a comparison once it holds
   on the side towards which the expression moves. *)
let absorbing_ltl ~check (net:Petri.t) =
  let lookup=Property.place_lookup net in
  let trends=Hashtbl.create 32 in
  let trend terms =
    match Hashtbl.find_opt trends terms with
    | Some directions->directions
    | None->
      let weights=Hashtbl.create (List.length terms) in
      List.iter(fun (p,w)->Hashtbl.add weights p w)terms;
      let down,up=ref true,ref true in
      Array.iter(fun (event:Petri.transition)->
        if !down || !up then begin
          check();
          let change=List.fold_left(fun total (p,n)->
            match Hashtbl.find_opt weights p with
            | None->total
            | Some w->Z.add total (Z.mul n w))Z.zero event.delta in
          down:= !down && Z.sign change<=0;
          up:= !up && Z.sign change>=0
        end)net.transitions;
      let directions= !down,!up in
      Hashtbl.add trends terms directions;
      directions in
  let value marking terms=List.fold_left(fun n (p,w)->Z.add n (Z.mul marking.(p) w))Z.zero terms in
  let comparison marking a b =
    match Property.linear ~check lookup a b with
    | None->None
    | Some(offset,terms)->
      let actual=Z.add offset (value marking terms) in
      let down,up=trend terms in
      let empty terms=fst(trend terms) && Z.equal Z.zero (value marking terms) in
      if Z.sign actual<=0 && down then Some true
      else if Z.sign actual>0 && up then Some false
      else if Z.sign offset<=0 && empty(List.filter(fun (_,w)->Z.sign w>0)terms) then Some true
      else if Z.sign offset>0 && empty(List.filter_map(fun (p,w)->
        if Z.sign w<0 then Some(p,Z.neg w) else None)terms) then Some false
      else None in
  let concrete=Property.concrete_predicate net in
  let evaluators=Hashtbl.create 32 in
  let evaluate atom marking =
    let rule=match Hashtbl.find_opt evaluators atom with
      | Some rule->rule
      | None->
        let rule=concrete atom in
        Hashtbl.add evaluators atom rule;rule in
    rule marking in
  fun trace formula->
    let tail=Array.length trace-1 in
    let dead=lazy(not(Array.exists(fun event->check();Petri.enabled event trace.(tail))net.transitions)) in
    let suffix=Hashtbl.create 8 in
    let exception Unknown in
    let at atom i =
      if i<>tail then
        match atom with
        | Deadlock->not(Array.exists(fun tr->check();Petri.enabled tr trace.(i))net.transitions)
        | _->evaluate atom trace.(i)
      else
        match Hashtbl.find_opt suffix atom with
        | Some answer->answer
        | None->
          let proof=if Lazy.force dead then
              Some(match atom with Deadlock->true | _->evaluate atom trace.(tail))
            else match atom with
              | True->Some true | False->Some false
              | Le(a,b)->comparison trace.(tail) a b
              | _->None in
          match proof with Some answer->Hashtbl.add suffix atom answer;answer | None->raise Unknown in
    if tail<0 then None else
    try Some(ltl_holds_with ~check ~atom:at (tail+1) tail formula) with Unknown->None

let replay_ltl_cycle ~check (net:Petri.t) ~loop firings =
  let length=List.length firings in
  if loop<0 || loop>=length then None else
  let initial=Petri.initial net in
  let markings=Array.make length initial and marking=ref initial in
  let events=Hashtbl.create (Array.length net.transitions) in
  Array.iter(fun (event:Petri.transition)->Hashtbl.add events event.id event)net.transitions;
  let exception Invalid_cycle in
  try
    List.iteri(fun i firing->
      check();markings.(i)<- !marking;
      match firing with
      | None->
        if Array.exists(fun event->check();Petri.enabled event !marking)net.transitions then raise Invalid_cycle
      | Some id->
        match Hashtbl.find_opt events id with
        | Some event when Petri.enabled event !marking->marking:=Petri.fire event !marking
        | _->raise Invalid_cycle)firings;
    if !marking=markings.(loop) then Some markings else None
  with Invalid_cycle->None

(* For a finite prefix, unknown suffix values remain unknown. In particular
   globally and strong until cannot be concluded from an unfinished prefix. *)
let ltl_prefix ~simplify ~concrete formula =
  let rec compile f=
    match ltl_constant simplify f with
    | Some value->fun _ _->Some value
    | None->
      let at = match f with
        | Neg f->let rule=compile f in fun trace i->Option.map not (rule trace i)
        | And fs->boolean false fs
        | Or fs->boolean true fs
        | AX f->let rule=compile f in fun trace i->rule trace (i+1)
        | (AF child | AG child) as temporal->
          let rule=compile child and decisive=match temporal with AF _->true | _->false in
          fun trace i->
            let rec loop j=
              if j=Array.length trace then None
              else if rule trace j=Some decisive then Some decisive else loop(j+1) in
            loop i
        | AU(left,right)->
          let l=compile left and r=compile right in
          fun trace i->
            let rec loop j=
              if j=Array.length trace then None
              else match r trace j with
              | Some true->Some true
              | r->combine_answers true [r;combine_answers false [l trace j;loop(j+1)]] in
            loop i
        | Deadlock->fun _ _->None
        | f->let rule=concrete f in fun trace i->Some(rule trace.(i)) in
      fun trace i->if i>=Array.length trace then None else at trace i
  and boolean decisive fs =
    let rules=List.map compile fs in
    fun trace i->combine_answers decisive (List.map(fun rule->rule trace i)rules) in
  let rule=compile formula in fun trace->rule trace 0

let targeted_ltl_witnesses ~check ~simplify ?on_prefix (net:Petri.t) structure pending on_lasso =
  let initial=Petri.initial net and events=net.transitions in
  let lookup=Property.place_lookup net in
  let seen_atoms=Hashtbl.create 32 in
  let rec atoms acc formula =
    check();
    match formula with
    | Neg f | AX f | AF f | AG f->atoms acc f
    | And fs | Or fs->List.fold_left atoms acc fs
    | AU(a,b)->atoms (atoms acc a) b
    | Le(a,b) when not(Hashtbl.mem seen_atoms formula)->
      Hashtbl.add seen_atoms formula ();
      if simplify formula<>formula then acc
      else (match Property.linear ~check lookup a b with
        | Some(offset,(_::_ as terms))->(offset,terms)::acc
        | _->acc)
    | _->acc in
  let targets=List.fold_left(fun acc (p:Property.t)->atoms acc p.formula)[] pending
    |>List.rev |>List.take 32 in
  if targets<>[] then begin
    let prefixes=Hashtbl.create 32 in
    let replay_prefix path =
      Option.iter(fun publish->
        if not(Hashtbl.mem prefixes path) && Hashtbl.length prefixes<128 then begin
          Hashtbl.add prefixes path ();
          let current=ref initial in
          let trace=Array.make (List.length path+1) initial in
          let playable=List.for_all(fun (step,event)->
            check();
            if not(Petri.enabled events.(event) !current) then false
            else begin
              current:=Petri.fire events.(event) !current;
              trace.(step+1)<- !current;
              true
            end)(List.mapi(fun step event->step,event)path) in
          if playable then publish (List.map(fun event->events.(event).id)path) trace
        end)on_prefix in
    let seen_lassos=Hashtbl.create 32 in
    let explore ?allow marking prefix =
      let cycles=Ltl_circuits.discover ~check ~marking ~depth_limit:32 ?allow net structure in
      List.iter(fun (cycle:Ltl_circuits.cycle)->
        check();
        let loop=List.length prefix in
        let path=prefix@cycle.events in
        let key=loop,path in
        if not(Hashtbl.mem seen_lassos key) then begin
          Hashtbl.add seen_lassos key ();
          let path=List.map(fun i->events.(i).id)path in
          let firings=List.map Option.some path in
          Option.iter(fun markings->on_lasso ~check path markings loop)
            (replay_ltl_cycle ~check net ~loop firings)
        end)cycles;
      cycles<>[] in
    let ready=Array.map(fun tr->check();Petri.enabled tr initial)events in
    let writers=Array.make (Array.length initial) [] in
    Array.iteri(fun i (event:Petri.transition)->
      check();
      if ready.(i) then List.iter(fun (p,change)->
        if Z.sign change>0 then writers.(p)<-i::writers.(p))event.delta)events;
    let search ~setup (offset,terms) =
      let coefficients=Hashtbl.create (List.length terms) in
      List.iter(fun (p,w)->Hashtbl.add coefficients p w)terms;
      let value marking=
        List.fold_left(fun n (p,w)->Z.add n (Z.mul w marking.(p)))offset terms in
      (* To cross from <= 0 use >= 1, and to cross from >= 1 use <= 0. *)
      let initial_value=value initial in
      let towards_positive=Z.sign initial_value<=0 in
      let deficit value=if towards_positive then Z.succ(Z.neg value) else value in
      let effects=Array.map(fun (event:Petri.transition)->
        check();
        let change=List.fold_left(fun n (p,d)->
          match Hashtbl.find_opt coefficients p with
          | Some w->Z.add n (Z.mul w d)
          | None->n)Z.zero event.delta in
        if towards_positive then change else Z.neg change)events in
      let neutral i=Z.equal effects.(i) Z.zero in
      let try_path marking prefix =
        if not(explore ~allow:neutral marking prefix) then
          ignore(explore marking prefix) in
      let batch remaining i =
        if Z.sign remaining<=0 then Z.zero else Z.cdiv remaining effects.(i) in
      let plan marking remaining i =
        let event=events.(i) in
        let count=batch remaining i in
        if Z.equal count Z.zero then Some 0
        else if Z.gt count (Z.of_int (if Option.is_some on_prefix then 128 else 16))
             || not(Petri.enabled event marking) then None
        else match Petri.max_enabled_repetitions event marking with
          | Some limit when Z.gt count limit->None
          | _->Some(Z.to_int count) in
      let attempt marking prefix i count =
        let rec fire marking rev count =
          check();
          if count=0 then try_path marking (List.rev rev)
          else if Petri.enabled events.(i) marking then
            fire (Petri.fire events.(i) marking) (i::rev) (count-1) in
        if count<=16 then begin
          if Hashtbl.length prefixes<32 then replay_prefix(prefix @ List.init count (fun _->i));
          fire marking (List.rev prefix) count
        end else replay_prefix(prefix @ List.init count (fun _->i)) in
      let candidates=Array.to_list(Array.mapi(fun i gain->i,gain)effects)
        |>List.filter(fun (_,gain)->Z.sign gain>0)
        |>List.stable_sort(fun (_,a) (_,b)->Z.compare b a) |>List.to_seq in
      let remaining=deficit initial_value in
      if setup then begin
        candidates |> Seq.filter_map(fun (i,_)->
          check();
          if Option.is_some(plan initial remaining i) then None else
          let repetitions=Z.pred (Z.min (Z.of_int 16) (batch remaining i)) in
          let enablers=List.concat_map(fun (p,need)->
            let change=Z.min Z.zero (Petri.delta events.(i) p) in
            let need=Z.sub need (Z.mul repetitions change) in
            if Z.lt initial.(p) need then List.take 8 writers.(p) else [])events.(i).pre
            |>List.sort_uniq Int.compare |>List.take 8 in
          List.find_map(fun before->
            check();
            let marking=Petri.fire events.(before) initial in
            Option.map(fun count->marking,before,i,count)(plan marking (deficit(value marking)) i))enablers
        ) |> Seq.take 8 |> Seq.iter(fun (marking,before,i,count)->attempt marking [before] i count)
      end else
        candidates |> Seq.filter_map(fun (i,_)->
          check();Option.map(fun count->i,count)(plan initial remaining i))
        |> Seq.take 8 |> Seq.iter(fun (i,count)->attempt initial [] i count) in
    List.iter (search ~setup:false) targets;
    ignore(explore initial []);
    List.iter (search ~setup:true) targets
  end

let short_ltl_witnesses ~check ~deadline net structure pending publish =
  let cycles=Ltl_circuits.discover ~check net structure in
  if cycles<>[] then begin
    let events=net.Petri.transitions and initial=Petri.initial net in
    let marking=Array.copy initial in
    let writers=Array.make (Array.length initial) [] in
    Array.iteri(fun event (tr:Petri.transition)->
      check();List.iter(fun(p,_)->writers.(p)<-event::writers.(p))tr.delta)events;
    let update=Ltl_circuits.update net marking in
    let enabled event=Petri.enabled events.(event) marking in
    let random=Random.State.make [|38455; 4342|] in
    let concrete=Property.concrete_predicate net in
    let exception Witness of string list * int in
    let try_property ~check (p:Property.t) observed =
      let stable_cycle=List.filter(fun (cycle:Ltl_circuits.cycle)->
        not(List.exists(fun p->List.mem p observed)cycle.support))cycles in
      let preferred=stable_cycle @ List.filter(fun c->not(List.memq c stable_cycle))cycles in
      let atoms=Hashtbl.create 8 in
      let rec collect=function
        | Neg f | AX f | AF f | AG f->collect f
        | And fs | Or fs->List.iter collect fs
        | AU(a,b)->collect a;collect b
        | f when not(Hashtbl.mem atoms f)->Hashtbl.add atoms f (Hashtbl.length atoms,concrete f)
        | _->() in
      collect p.formula;
      let valuation ()=
        let values=Array.make (Hashtbl.length atoms) false in
        Hashtbl.iter(fun _ (i,holds)->values.(i)<-holds marking)atoms;values in
      let rec replay path values next =
        match path with
        | []->next values
        | event::rest when enabled event->
          let value=valuation() in
          update true event;
          Fun.protect ~finally:(fun()->update false event) (fun()->replay rest (value::values) next)
        | _->() in
      let attempt path=
        check();
        replay path [] (fun prefix->
          let rec try_cycles left = function
            | _ when left=0->()
            | []->()
            | (cycle:Ltl_circuits.cycle)::rest->
              let played=ref false in
              replay cycle.events prefix (fun values->
                played:=true;
                let values=Array.of_list(List.rev values) in
                let atom f i=let column,_=Hashtbl.find atoms f in values.(i).(column) in
                if not(ltl_holds_with ~check ~atom (Array.length values) (List.length path) p.formula)
                then raise(Witness(List.map(fun i->events.(i).id)(path@cycle.events),List.length path)));
              let changes_observed (c:Ltl_circuits.cycle)=
                List.exists(fun p->List.mem p observed)c.support in
              let rest=if !played then List.filter changes_observed rest else rest in
              try_cycles (left-1) rest in
          try_cycles 4 preferred) in
      let candidates=List.concat_map(Array.get writers)observed |>List.sort_uniq Int.compare in
      let ready,blocked=List.partition enabled candidates in
      let direct=List.take 256 (ready@blocked) in
      let first_steps=List.take 32 ready in
      let extend candidates=
        List.fold_left(fun xs i->List.fold_left(fun xs (q,_)->writers.(q)@xs)xs events.(i).pre)candidates candidates
        |>List.sort_uniq Int.compare |>List.take 2048 in
      let local=extend(extend direct) in
      let after first q=Z.add initial.(q)(Petri.delta events.(first) q) in
      let enabled_after first i=
        List.for_all(fun(q,w)->Z.geq(after first q)w)events.(i).pre in
      attempt [];
      List.iter(fun first->attempt [first])first_steps;
      List.iter(fun first->
        List.iter(fun last->if enabled_after first last then attempt [first;last])direct
      )first_steps;
      List.iter(fun first->
        List.iter(fun last->
          if not(enabled_after first last) then
            List.iter(fun(q,w)->
              if Z.lt (after first q)w then
                writers.(q) |> List.filter (enabled_after first) |> List.take 16
                |> List.iter(fun setup->attempt [first;setup;last]))events.(last).pre
        )direct
      )first_steps;
      let rec sample rev depth =
        if depth=0 then List.rev rev else begin
          check();
          let primary=List.filter enabled direct in
          let choices=if primary<>[] && Random.State.int random 20<13 then primary
            else List.filter enabled local in
          match choices with []->List.rev rev | _->
            let event=List.nth choices (Random.State.int random (List.length choices)) in
            update true event;
            Fun.protect ~finally:(fun()->update false event)
              (fun()->sample (event::rev)(depth-1))
        end in
      for _=1 to 512 do
        attempt (sample [] (1+Random.State.int random 24))
      done in
    List.iteri(fun i (p:Property.t)->
      check();
      let now=Unix.gettimeofday() in
      let limit=now+.(deadline-.now)/.float_of_int(List.length pending-i) in
      let check_local ()=check();if Unix.gettimeofday()>=limit then raise Budget in
      match Ltl_structure.affected_places ~check net [p.formula] with
      | Some places when places<>[]->
        (try try_property ~check:check_local p places with
         | Witness(path,loop)->publish p.id false (Some(path,loop))
         | Budget->())
      | _->())pending
  end

let guarded_ltl_circuits ~check ~deadline (net:Petri.t) structure pending on_lasso =
  if Array.length net.places<=512 && Array.length net.transitions<=1024 then begin
    let open Property in
    let stable = function
      | Or [Neg a;AU(b,c)] | Or [AU(b,c);Neg a]
        when a=b && marking_predicate a && marking_predicate c->Some(a,c)
      | _->None in
    let rec recurrence = function
      | Neg(AG(AU(AF b,AX c))) when fireability_predicate b && fireability_predicate c->
        Some(b,c)
      | And fs->List.find_map recurrence fs
      | _->None in
    let rec classify = function
      | AG(AF f) | AG(Neg(AG(Neg(AF f))))->
        Option.map(fun (a,b)->`Stable(a,b))(stable f)
      | AX f->classify f
      | AF f->Option.map(fun (b,c)->`Recurring(b,c))(recurrence f)
      | _->None in
    let targets=List.filter_map(fun (p:Property.t)->
      check();Option.map(fun goal->p,goal)(classify p.formula))pending in
    if targets<>[] then begin
      let events=net.transitions and initial=Petri.initial net in
      let transition=Property.transition_lookup net in
      let rec seeds depth marking path =
        if depth=0 then [marking,path] else
        match Array.to_list(Array.mapi(fun i t->i,t)events)
          |>List.filter(fun (_,t)->check();Petri.enabled t marking) with
        | [i,t]->seeds(depth-1)(Petri.fire t marking)(i::path) @ [marking,path]
        | _->[marking,path] in
      let seeds=seeds 3 initial [] in
      let demand=Reachability_feedback.demands ~check ~transition (Reachability_feedback.create net) in
      let demands f=Option.value ~default:[] (demand f) in
      let bounds=Array.map(Option.value ~default:Z.zero)structure.Ltl_structure.bounds
      and certified=Array.map Option.is_some structure.bounds in
      List.iteri(fun i ((p:Property.t),goal)->
        let now=Unix.gettimeofday() in
        let until=now+.max 0. (deadline-.now)/.float_of_int(List.length targets-i) in
        let check ()=check();if Unix.gettimeofday()>=until then raise Budget in
        let exception Found in
        let replay path loop =
          let firings=List.map(fun i->events.(i).Petri.id)path in
          match replay_ltl_cycle ~check net ~loop (List.map Option.some firings) with
          | Some markings when not(ltl_holds ~check net markings loop p.formula)->
            on_lasso ~check firings markings loop;raise Found
          | _->false in
        let try_seed (seed,reverse_start) =
          let prefix=List.rev reverse_start in
          let loop=List.length prefix in
          match goal with
          | `Recurring(b,c)->
            let guard f=
              let alternatives=demands f in
              fun (tr:Petri.transition)->
                List.exists(fun wanted->Explicit.demand_leq wanted tr.pre)alternatives in
            Ltl_circuits.balanced ~check ~seed ~allowed:(fun _->true)
              ~required:[guard b;guard c] ~accept:(fun cycle->replay (prefix@cycle) loop) net
          | `Stable(a,b)->
            let guards=demands a in
            if guards<>[] then
            Option.iter(fun observed->
              let allowed i=List.for_all(fun (p,_)->not(List.mem p observed))events.(i).delta in
              let accept cycle =
                let touched=List.concat_map(fun i->Petri.Arcs.touched events.(i))cycle
                  |>List.sort_uniq Int.compare in
                let disabled=Array.map(fun (tr:Petri.transition)->
                  List.exists(fun (p,_)->List.mem p touched)tr.delta)events in
                let budget=Planner_budget.{started=Unix.gettimeofday();seconds=max 0. (until-.Unix.gettimeofday())} in
                let search=Explicit.create_coverability_search ~check ~budget net
                  ~disabled ~initial:seed ~certified ~bounds structure.sums ~cache_terms:16384 in
                List.exists(fun guard->
                  match search ~deadline:(min until (Unix.gettimeofday()+.0.35)) guard with
                  | Explicit.Covered path->replay (prefix@path@cycle) (loop+List.length path)
                  | _->false)guards in
              Ltl_circuits.balanced ~check ~seed ~allowed ~required:[] ~accept net
            )(Ltl_structure.affected_places ~check net [a;b]) in
        try List.iter try_seed seeds with Found | Budget | Planner_budget.Exhausted->())targets
    end
  end

(* A counterexample to GF p has a reachable cycle entirely outside p.
   Prefer increasing the violated comparison until that region is reached,
   then sample firings that stay in it and try comparison-preserving circuits. *)
let ltl_recurrence_witnesses ~check ~deadline (net:Petri.t) structure pending on_lasso =
  let place=Property.place_lookup net in
  let targets=List.filter_map(fun (p:Property.t)->
    match p.formula with
    | AG(AF(Le(a,b))) | AG(Neg(AG(Neg(Le(a,b)))))->
      Property.linear ~check place a b
    | _->None)pending |> List.sort_uniq compare in
  let events=net.transitions in
  let length=List.length targets in
  List.iteri(fun i (offset,terms)->
    let now=Unix.gettimeofday() in
    let until=now+.max 0. (deadline-.now)/.float_of_int(length-i) in
    let check_local ()=check();if Unix.gettimeofday()>=until then raise Budget in
    let coefficients=Array.make (Array.length net.places) Z.zero in
    List.iter(fun (p,w)->coefficients.(p)<-w)terms;
    let value marking=List.fold_left(fun n (p,w)->Z.add n (Z.mul w marking.(p)))offset terms in
    let delta_of (event:Petri.transition)=
      List.fold_left(fun n (p,d)->Z.add n (Z.mul coefficients.(p) d))Z.zero event.delta in
    let prefer event marking=
      let n=value marking and delta=delta_of event in
      if Z.sign n>0 then Z.sign(Z.add n delta)>0 else Z.sign delta>0 in
    let exception Found in
    let accept path loop =
      match replay_ltl_cycle ~check:check_local net ~loop path with
      | Some markings when
          let rec violates j=j=Array.length markings || (Z.sign(value markings.(j))>0 && violates(j+1)) in
          violates loop->
        on_lasso ~check:check_local (List.filter_map Fun.id path) markings loop;
        raise Found
      | _->() in
    let tried=Hashtbl.create 32 in
    let observe depth marking path =
      if Z.sign(value marking)>0 && Hashtbl.length tried<32 && not(Hashtbl.mem tried marking) then begin
        Hashtbl.add tried marking ();
        let neutral i=Z.equal (delta_of events.(i)) Z.zero in
        let cycles=Ltl_circuits.discover ~check:check_local ~marking ~depth_limit:12 ~allow:neutral net structure in
        List.iter(fun (cycle:Ltl_circuits.cycle)->
          let prefix=List.rev_map Option.some path in
          let suffix=List.map(fun i->Some events.(i).id)cycle.events in
          accept (prefix@suffix) depth)cycles
      end in
    try
      walks ~check:check_local ~samples:64 ~lasso_depth:256 ~prefer net ~observe ~deadlock:ignore
        ~lasso:(fun path markings loop->
          let firings=List.rev_map Option.some path in
          let firings=if List.length firings=Array.length markings then firings else firings@[None] in
          accept firings loop)
    with Found | Budget->())targets

let ltl ~check ~deadline ?structure ?publish_prefix ?publish_absorbing
    (net:Petri.t) config properties ~on_input publish =
  let input=Property.load_ltl properties in
  on_input(List.length input);
  let validate=Property.validator net in
  List.iter(fun (p:Property.t)->check();validate p.formula)input;
  let structure=match structure with Some structure->structure | None->Ltl_structure.analyze ~check net in
  let simplify=Ltl_structure.simplify_atoms ~check net structure in
  let concrete=Property.concrete_predicate net and initial=Petri.initial net in
  let first=Array.to_list net.transitions |> List.filter(fun tr->check();Petri.enabled tr initial) in
  let can_check_first=first<>[] && List.length first<=4096 in
  let next=Array.copy initial in
  let first_pass f =
    let holds=ltl_prefix ~simplify ~concrete f in
    holds [|initial|]=Some true ||
    if not can_check_first then false else
    List.for_all(fun (tr:Petri.transition)->
      check();
      List.iter(fun (p,d)->next.(p)<-Z.add initial.(p)d)tr.delta;
      let value=holds [|initial;next|] in
      List.iter(fun (p,_)->next.(p)<-initial.(p))tr.delta;
      value=Some true)first in
  let pending=ref(List.filter(fun (p:Property.t)->
    match ltl_constant simplify p.formula with
    | Some answer->publish p.id answer None;false
    | None when first_pass p.formula->publish p.id true None;false
    | None->true)input) in
  if !pending=[] then raise Finished;
  let publish_quick id answer witness =
    publish id answer witness;
    pending:=List.filter(fun (p:Property.t)->p.id<>id)!pending in
  let on_lasso ~check path markings loop =
    List.iter(fun (p:Property.t)->
      if not(ltl_holds ~check net markings loop p.formula) then
        publish_quick p.id false (Some(path,loop))
    )!pending;
    if !pending=[] then raise Finished in
  let now=Unix.gettimeofday() in
  ltl_recurrence_witnesses ~check ~deadline:(now+.min 5. (max 0. (deadline-.now)*.0.2))
    net structure !pending on_lasso;
  let now=Unix.gettimeofday() in
  guarded_ltl_circuits ~check ~deadline:(now+.min 14. ((deadline-.now)*.0.55))
    net structure !pending on_lasso;
  let now=Unix.gettimeofday() in
  let quick_deadline=now+.(deadline-.now)*.0.7 in
  let targeted_deadline=now+.min 5. ((deadline-.now)*.0.35) in
  let check_targeted ()=check();if Unix.gettimeofday()>=targeted_deadline then raise Budget in
  let rec prefix_obligation = function
    | AG f | AF f->Property.marking_predicate f
    | And fs | Or fs->List.for_all prefix_obligation fs
    | Neg f->prefix_obligation f
    | f->Property.marking_predicate f in
  let on_prefix=Option.bind publish_prefix (fun publish_prefix->
    let obligations=List.filter_map(fun (p:Property.t)->
      if prefix_obligation p.formula then Some(p.id,ltl_prefix ~simplify ~concrete p.formula)
      else None)!pending in
    if (obligations=[] && Option.is_none publish_absorbing) ||
       Array.length net.places>(8*1024*1024/129/(Sys.word_size/8)) then None
    else
      let absorbing=absorbing_ltl ~check:check_targeted net in
      Some(fun path trace->
      List.iter(fun (id,holds)->
        check_targeted();
        if List.exists(fun (p:Property.t)->p.id=id)!pending && holds trace=Some false then begin
          publish_prefix id path;
          pending:=List.filter(fun (p:Property.t)->p.id<>id)!pending
        end)obligations;
      Option.iter(fun publish_absorbing->
        List.iter(fun (p:Property.t)->
          check_targeted();
          if absorbing trace p.formula=Some false then begin
            publish_absorbing p.id path;
            pending:=List.filter(fun (q:Property.t)->q.id<>p.id) !pending
          end)!pending)publish_absorbing;
      if !pending=[] then raise Finished)) in
  (try targeted_ltl_witnesses ~check:check_targeted ~simplify ?on_prefix net structure !pending on_lasso
   with Budget->());
  (try short_ltl_witnesses
    ~check:(fun()->check();if Unix.gettimeofday()>=quick_deadline then raise Budget)
    ~deadline:quick_deadline net structure !pending publish_quick
   with Budget->());
  if !pending=[] then raise Finished;
  let now=Unix.gettimeofday() in
  let sampling_deadline=now+.(deadline-.now)*.0.85 in
  let marking_bytes=Int.max 1 (Array.length net.places)*(Sys.word_size/8) in
  let lasso_depth=Config.memory_bytes config.Config.memory/32/marking_bytes in
  let sample ~deadline ?prefer ?samples ?seed () =
    try walks ~check:(fun()->check();if Unix.gettimeofday()>=deadline then raise Budget)
       ~lasso_depth ?samples ?seed ?prefer net ~observe:(fun _ _ _->())
       ~deadlock:(fun _->()) ~lasso:(fun path markings loop->on_lasso ~check (List.rev path) markings loop)
    with Budget->() in
  let concrete=Property.concrete_predicate net and initial=Petri.initial net in
  let pending_id id=List.exists(fun (p:Property.t)->p.id=id)!pending in
  let eventualities=List.filter_map(fun (p:Property.t)->match p.formula with
    | AF target when fireability_predicate target || cardinality_predicate target->
      let holds=concrete target in
      if holds initial then begin
        publish p.id true None;
        pending:=List.filter(fun (q:Property.t)->q.id<>p.id) !pending;
        None
      end else Some(p.id,(fun event marking->not(holds(Petri.fire event marking))))
    | _->None)!pending in
  if !pending=[] then raise Finished;
  sample ~deadline:(now+.(sampling_deadline-.now)*.0.60) ();
  let directed_deadline=now+.(sampling_deadline-.now)*.0.82 in
  List.iteri(fun i (id,prefer)->
    if pending_id id then begin
      let now=Unix.gettimeofday() in
      sample ~prefer ~samples:64 ~seed:(38455+i)
        ~deadline:(now+.(directed_deadline-.now)/.float_of_int (List.length eventualities-i)) ()
    end)eventualities;
  let rec atoms acc = function
    | (Le _ | Fireable _) as atom->atom::acc
    | Neg f | AX f | AF f | AG f->atoms acc f
    | And fs | Or fs->List.fold_left atoms acc fs
    | AU(a,b)->atoms (atoms acc a) b
    | _->acc in
  let targets=List.fold_left(fun acc (p:Property.t)->atoms acc p.formula)[] !pending
    |> List.sort_uniq compare |> List.take 8 in
  List.iteri(fun i target->
    let now=Unix.gettimeofday() in
    let holds=concrete target in
    let observed=holds initial in
    let prefer event marking=holds(Petri.fire event marking)<>observed in
    sample ~prefer ~samples:16 ~seed:(4342+i)
      ~deadline:(now+.(sampling_deadline-.now)/.float_of_int (List.length targets-i)) ()
  )targets;
  if !pending<>[] then sample ~deadline:sampling_deadline ~seed:4342 ();
  if !pending<>[] then begin
    let reduction=Reduction.analyze ~check net config in
    let simplify=Property.simplify_reachable ~check net reduction in
    List.iter(fun (p:Property.t)->
      Option.iter(fun answer->publish p.id answer None)(ltl_constant simplify p.formula))!pending
  end

type phase = { entry : string; separator : string; after : Petri.t }

(* A unique initial firing and a non-replenished place that it empties
   certify that the initial marking is disjoint from the entire suffix.
   Every guard on that place is impossible in the suffix. *)
let initial_phase ~check (net:Petri.t) =
  let initial=Petri.initial net in
  let enabled=ref None in
  let exception Multiple in
  try
    Array.iter(fun tr->
      check();
      if Petri.enabled tr initial then
        match !enabled with
        | None->enabled:=Some tr
        | Some _->raise Multiple)net.transitions;
    Option.bind !enabled (fun tr->
      let non_replenished=Array.make (Array.length initial) true in
      Array.iter(fun (event:Petri.transition)->
        check();
        List.iter(fun (p,delta)->if Z.sign delta>0 then non_replenished.(p)<-false)event.delta
      )net.transitions;
      match List.find_opt(fun (p,d)->
        non_replenished.(p) && Z.sign d<0 && Z.equal (Z.neg d)initial.(p))tr.delta with
      | None->None
      | Some(separator,_)->
        let seed=Petri.fire tr initial in
        let transitions=Array.to_list net.transitions |> List.filter(fun (event:Petri.transition)->
          check();
          match List.assoc_opt separator event.pre with
          | Some need->Z.sign need<=0
          | None->true) |> Array.of_list in
        let places=Array.mapi(fun p (place:Petri.place)->{place with initial=seed.(p)})net.places in
        Some {entry=tr.id;separator=net.places.(separator).id;after={net with places;transitions}})
  with Multiple->None

let state_space ?(on_bounds=ignore) ?(on_witness=fun _ _ _->())
    ~check ~deadline (net:Petri.t) config ~on_total publish =
  let total=total_bound ~check net in
  Option.iter on_total total;
  let max_place=ref None and max_total=ref total in
  let certified_bounds=ref None in
  let best_place=ref Z.zero and best_total=ref Z.zero in
  let published_place=ref false and published_total=ref false in
  let observe _ marking _ =
    check();
    let maximum=Array.fold_left Z.max Z.zero marking in
    let sum=Array.fold_left Z.add Z.zero marking in
    best_place:=Z.max !best_place maximum;best_total:=Z.max !best_total sum;
    if not !published_place && Option.fold ~none:false ~some:(Z.equal !best_place)!max_place then begin
      publish "max_token_in_place" !best_place;published_place:=true
    end;
    if not !published_total && Option.fold ~none:false ~some:(Z.equal !best_total)!max_total then begin
      publish "max_token_per_marking" !best_total;published_total:=true
    end in
  let initial=Petri.initial net in
  observe 0 initial [];
  (try
     let groups=Nupn.groups ~check ~certificate:true net in
     max_place:=Some(if Array.length net.places=0 then Z.zero else Z.one);
     let units=Z.of_int(List.length groups) in
     max_total:=Some(Option.fold ~none:units ~some:(Z.min units)total);
     on_total (Option.get !max_total);
     observe 0 initial []
   with Status.Error((Status.Unsupported | Status.Invalid_input),_)->());
  if not(!published_place && !published_total) && !max_place=None then begin
    let now=Unix.gettimeofday() in
    let share=if Array.length net.places>384 || Array.length net.transitions>1024 then 0.8 else 0.5 in
    let analysis_deadline=now+.(deadline-.now)*.share in
    let reduction=
      try
        let check ()=check();if Unix.gettimeofday()>=analysis_deadline then raise Budget in
        Some(Reduction.analyze ~check net config)
      with Budget->None in
    Option.iter(fun reduction->
      let bounds=Reduction.bounds reduction and certified=Reduction.certified reduction in
      certified_bounds:=Some(bounds,certified);
      let invariant_limits=Array.mapi(fun p b->
        if (Reduction.invariant_bounds reduction).(p) then Some b else None)bounds in
      on_bounds (Array.to_list(Array.mapi(fun p cap->
        Option.map(fun cap->net.places.(p).id,cap)cap)invariant_limits) |> List.filter_map Fun.id);
      if Array.for_all Fun.id certified then begin
        max_place:=Some(Array.fold_left Z.max Z.zero bounds);
        let sum=Array.fold_left Z.add Z.zero bounds in
        max_total:=Some(Option.fold ~none:sum ~some:(Z.min sum)!max_total);
        observe 0 initial []
      end;
      Option.iter(fun cap->
        max_total:=Some(Option.fold ~none:cap ~some:(Z.min cap)!max_total);
        on_total (Option.get !max_total))
        (Marking_facts.total_upper ~check ~bounds:invariant_limits (Reduction.marking_sums reduction));
      observe 0 initial [];
      if config.Config.auto_strat && not(!published_place && !published_total) then begin
        let timeout=min 20. (max 0. (deadline-.Unix.gettimeofday())) in
        let on_result key value path=
          let best,cap,published=if key="max_token_in_place" then best_place,max_place,published_place
            else best_total,max_total,published_total in
          best:=value;cap:=Some value;
          if not !published then begin
            publish key value;published:=true;
            on_witness key value path
          end;
          if key="max_token_per_marking" then on_total value in
        ignore(Explicit.state_space_witnesses ~check ~timeout ~on_result net reduction)
      end)reduction
  end;
  if config.Config.auto_strat && (Array.length net.places>384 || Array.length net.transitions>1024)
      && not(!published_place && !published_total) then begin
    let until=min deadline (Unix.gettimeofday()+.1.) in
    (try
       let check_sample ()=check();if Unix.gettimeofday()>=until then raise Budget in
       walks ~check:check_sample ~samples:16 net ~observe
         ~deadlock:ignore ~lasso:(fun _ _ _->())
     with Budget->());
    let equation=Petri.reduction_net net in
    let indices=List.init (Array.length initial) Fun.id in
    let now=Unix.gettimeofday() in
    let available=max 0. (min 8. (deadline-.now)) in
    let probe per_place best maximum published until =
      let rec search retries =
        if retries>0 && not !published && Unix.gettimeofday()<until then begin
          let previous= !best in
          let threshold=Z.succ previous in
          let places=match per_place,!certified_bounds with
            | true,Some(bounds,certified)->
              List.filter(fun i->not certified.(i) || Z.geq bounds.(i) threshold)indices
            | _->indices in
          let result=if places=[] then State_equation.Excluded else
            State_equation.threshold_marking ~per_place ~check ~deadline:until equation places threshold in
          match result with
          | Excluded->
            maximum:=Some previous;observe 0 initial [];
            if not per_place then on_total previous
          | Candidate counts->
            Explicit.schedule_firings ~check ~deadline:until net initial counts ~observe:(fun marking _->
              observe 0 marking [];not !published && Z.equal !best previous);
            if Z.gt !best previous then search(retries-1)
          | Unknown->()
        end in
      search 3 in
    probe true best_place max_place published_place (now+.available*.0.5);
    probe false best_total max_total published_total (now+.available)
  end;
  if config.Config.auto_strat && not(!published_place && !published_total) then begin
    let deadline=min deadline (Unix.gettimeofday()+.2.) in
    let equation=Petri.reduction_net net in
    let indices=List.init (Array.length initial) Fun.id in
    let candidates=List.filter_map(fun (per_place,published,cap)->
      if !published then None else
      Option.map(fun (ceiling,counts)->
        cap:=Some(Option.fold ~none:ceiling ~some:(Z.min ceiling) !cap);
        counts)(State_equation.maximize_marking ~per_place ~check ~deadline equation indices))
      [false,published_total,max_total;true,published_place,max_place] in
    if !max_total<>total then Option.iter on_total !max_total;
    observe 0 initial [];
    List.iter(fun counts->if not(!published_place && !published_total) then
      Explicit.schedule_firings ~check ~deadline net initial counts ~observe:(fun marking _->
        observe 0 marking [];
        !published_place && !published_total))candidates
  end;
  if (not !published_place && !max_place<>None)
     || (not !published_total && !max_total<>None) then begin
    Array.iter(fun tr->
      check();if Petri.enabled tr initial then observe 1 (Petri.fire tr initial) [tr.id]
    )net.transitions;
    if not(!published_place && !published_total) then
      walks ~check net ~observe:(fun depth marking path->
        observe depth marking path;
        if !published_place && !published_total then raise Finished)
        ~deadlock:(fun _->()) ~lasso:(fun _ _ _->())
  end
