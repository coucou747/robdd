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

let ltl ~check ~deadline ?structure (net:Petri.t) config properties ~on_input publish =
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
  let now=Unix.gettimeofday() in
  let quick_deadline=now+.(deadline-.now)*.0.7 in
  let publish_quick id answer witness =
    publish id answer witness;
    pending:=List.filter(fun (p:Property.t)->p.id<>id)!pending in
  (try short_ltl_witnesses
    ~check:(fun()->check();if Unix.gettimeofday()>=quick_deadline then raise Budget)
    ~deadline:quick_deadline net structure !pending publish_quick
   with Budget->());
  if !pending=[] then raise Finished;
  let now=Unix.gettimeofday() in
  let sampling_deadline=now+.(deadline-.now)*.0.85 in
  let marking_bytes=Int.max 1 (Array.length net.places)*(Sys.word_size/8) in
  let lasso_depth=Config.memory_bytes config.Config.memory/32/marking_bytes in
  let on_lasso path markings loop =
    pending:=List.filter(fun (p:Property.t)->
      if ltl_holds ~check net markings loop p.formula then true
      else (publish p.id false (Some(List.rev path,loop));false)
    )!pending;
    if !pending=[] then raise Finished in
  let sample ~deadline ?prefer ?samples ?seed () =
    try walks ~check:(fun()->check();if Unix.gettimeofday()>=deadline then raise Budget)
       ~lasso_depth ?samples ?seed ?prefer net ~observe:(fun _ _ _->())
       ~deadlock:(fun _->()) ~lasso:on_lasso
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

let state_space ~check ~deadline (net:Petri.t) config ~on_total publish =
  let total=total_bound ~check net in
  Option.iter on_total total;
  let max_place=ref None and max_total=ref total in
  let published_place=ref false and published_total=ref false in
  let observe _ marking _ =
    check();
    let maximum=Array.fold_left Z.max Z.zero marking in
    let sum=Array.fold_left Z.add Z.zero marking in
    if not !published_place && Option.fold ~none:false ~some:(Z.equal maximum)!max_place then begin
      publish "max_token_in_place" maximum;published_place:=true
    end;
    if not !published_total && Option.fold ~none:false ~some:(Z.equal sum)!max_total then begin
      publish "max_token_per_marking" sum;published_total:=true
    end in
  let initial=Petri.initial net in
  observe 0 initial [];
  (try
     let groups=Nupn.groups ~check ~certificate:true net in
     max_place:=Some(if Array.length net.places=0 then Z.zero else Z.one);
     let units=Z.of_int(List.length groups) in
     max_total:=Some(Option.fold ~none:units ~some:(Z.min units)total);
     observe 0 initial []
   with Status.Error((Status.Unsupported | Status.Invalid_input),_)->());
  if not(!published_place && !published_total) && !max_place=None then begin
    let now=Unix.gettimeofday() in
    let analysis_deadline=now+.(deadline-.now)*.0.5 in
    try
      let check ()=check();if Unix.gettimeofday()>=analysis_deadline then raise Budget in
      let reduction=Reduction.analyze ~check net config in
      let bounds=Reduction.bounds reduction in
      if Array.for_all Fun.id (Reduction.certified reduction) then begin
        max_place:=Some(Array.fold_left Z.max Z.zero bounds);
        let sum=Array.fold_left Z.add Z.zero bounds in
        max_total:=Some(Option.fold ~none:sum ~some:(Z.min sum)!max_total);
        observe 0 initial []
      end
    with Budget->()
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
