open Property
open Early_common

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
