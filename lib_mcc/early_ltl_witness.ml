open Property
open Early_common
open Early_ctl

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

