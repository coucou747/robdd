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
  try Robdds.C68MT.with_deadline ~seconds (fun()->check_probe();run check_probe deadline)
  with Budget | Finished | Planner_budget.Exhausted | Robdds.C68MT.Deadline_exceeded -> ()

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
