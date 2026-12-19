open Property
open Early_common
open Early_ltl_witness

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

