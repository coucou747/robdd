module C = Colored_pnml
module M = C.Model
module S = C.Simulation

type firing = { event : int; binding : (int * int) list }

let replay ~check (model:M.t) initial path =
  List.fold_left(fun marking move->
    check();
    let event=model.events.(move.event) in
    let env=Array.make (Array.length model.variables) (-1) in
    List.iter(fun (variable,color)->env.(variable)<-color)move.binding;
    if not(M.check_guard ~check env event.guard) then
      Status.fail Internal_error "invalid color guard in upper-bound witness";
    let before=C.Bindings.bags ~check env event.inputs
    and after=C.Bindings.bags ~check env event.outputs in
    match S.successor marking before after with
    | Some marking->marking
    | None->Status.fail Internal_error "disabled firing in colored upper-bound witness"
  )initial path

(* The aggregate path is a proposal. Join each step against the real
   marking, keep alternate bindings on failure, then replay any witness
   with the original arc multiplicities and color guards. *)
let concretize ~check ~deadline (model:M.t) initial plans event_ids steps =
  let exception Stop in
  let exception Witness of firing list in
  let visited=Hashtbl.create 32 and work=ref 0 in
  let check () =
    check();
    if Unix.gettimeofday()>=deadline then raise Stop in
  let rec follow offset marking path steps =
    check();
    match steps with
    | []->raise(Witness(List.rev path))
    | (_,count)::tail when Z.equal count Z.zero->follow offset marking path tail
    | (id,count)::tail->
      let seen=match Hashtbl.find_opt visited offset with
        | Some seen->seen
        | None->let seen=S.States.create 4 in Hashtbl.add visited offset seen;seen in
      if not(S.States.mem seen marking) then begin
        incr work;
        if !work>8_192 then raise Stop;
        S.States.add seen marking ();
        let index=Hashtbl.find event_ids id in
        let plan=plans.(index) in
        S.each_projected_firing ~check model plan marking (fun env next->
          let binding=List.map(fun variable->variable,env.(variable))plan.event.variables in
          follow (offset+1) next ({event=index;binding}::path) ((id,Z.pred count)::tail))
      end in
  try follow 0 initial [] steps;None with
  | Stop->None
  | Witness path->Some (replay ~check model initial path,path)

let run ~check ~timeout (config:Config.t) (model:M.t) aggregate queries ~observe =
  let exception Stop in
  let deadline=Unix.gettimeofday()+.timeout in
  let check ()=check();if Unix.gettimeofday()>=deadline then raise Stop in
  try
    check();
    let net=Petri.{places=Array.map(fun (place:Petri.Arcs.place)->
      {id=place.id;initial=place.initial})aggregate.Petri.Arcs.places;
      transitions=aggregate.transitions;metadata=[]} in
    let reduction=Reduction.analyze ~check net config in
    let proposals=Explicit.upper_bound_witnesses ~workers:config.workers
      ~timeout:(max 0. (min (timeout*.0.5) (deadline-.Unix.gettimeofday())))
      ~check ~on_result:(fun _ _->()) net reduction queries in
    let plans=S.prepare ~check model in
    let events=Hashtbl.create (Array.length plans) in
    Array.iteri(fun i (event:M.event)->Hashtbl.add events event.id i)model.events;
    let initial=S.initial model in
    let rec visit = function
      | []->()
      | (id,(bound,steps))::tail->
        check();
        let now=Unix.gettimeofday() in
        let share=now+.(deadline-.now)/.float(List.length tail+1) in
        let witness=concretize ~check ~deadline:share model initial plans events steps in
        observe id bound witness;
        visit tail in
    visit (List.rev proposals)
  with Stop | Out_of_memory -> ()

let to_json (model:M.t) path =
  `List(List.map(fun step->
    `Assoc["transition",`String model.events.(step.event).id;
      "binding",`List(List.map(fun (variable,rank)->`List[`Int variable;`Int rank])step.binding)])path)

let sum_delta places (event:Petri.Arcs.transition) =
  List.fold_left(fun n place->Z.add n (Petri.delta event place))Z.zero places

let common_ceiling ~check ~timeout (net:Petri.Arcs.t) places ceiling =
  let initial=List.fold_left(fun n p->Z.add n net.places.(p).initial)Z.zero places in
  if Z.gt initial ceiling then false else
  let open State_equation in
  let sum=application "+" (List.map place_name places) in
  let goals=Array.to_list net.transitions |> List.filter_map(fun event->
    let delta=sum_delta places event in
    if Z.sign delta<=0 then None else
    let guard=List.map(fun (p,n)->application ">=" [place_name p;number n])event.pre in
    let exceeds=application ">=" [sum;number(Z.sub (Z.succ ceiling) delta)] in
    let within=application "<=" [sum;number ceiling] in
    Some(event.id,application "and" (within::exceeds::guard))) in
  (* Every reachable aggregate marking satisfies the state equation. Only
     increasing events need to be ruled out at the proposed boundary. *)
  List.length (excluded ~check ~timeout net goals)=List.length goals

let extend ~check ~deadline (model:M.t) (aggregate:Petri.Arcs.t) (config:Config.t)
    ~pool ~ceiling ~initial ~prefix ~target =
  let exception Stop in
  let check ()=check();if Unix.gettimeofday()>=deadline then raise Stop in
  try
    check();
    (* Stay on the saturated pool when looking for a suffix. Dropping
       events here restricts only the witness search. *)
    let net=Petri.{places=Array.map(fun (p:Petri.Arcs.place)->
      {id=p.id;initial=p.initial})aggregate.places;
      transitions=Array.to_list aggregate.transitions
        |> List.filter(fun event->Z.equal (sum_delta pool event) Z.zero) |> Array.of_list;
      metadata=[]} in
    let caps=Colored_capacity.global ~check aggregate in
    let certified=Array.map Option.is_some caps in
    let bounds=Array.map (Option.value ~default:Z.zero) caps in
    List.iter(fun p->certified.(p)<-true;bounds.(p)<-Z.min ceiling
      (Option.value ~default:ceiling caps.(p)))pool;
    let sums=[Array.of_list pool,ceiling] in
    let plans=S.prepare ~check model in
    let events=Hashtbl.create (Array.length model.events) in
    Array.iteri(fun i (event:M.event)->Hashtbl.add events event.id i)model.events;
    let budget=Planner_budget.create ~timeout:(min config.timeout (max 0. (deadline-.Unix.gettimeofday()))) in
    let preferred=ref None in
    let rec advance marking path =
      check();
      let value=S.token_total marking target in
      if Z.geq value ceiling then Some(marking,path) else
      let initial=Array.mapi(fun p _->S.token_total marking p)net.places in
      let try_path excluded =
        let disabled=Array.init (Array.length net.transitions) (fun i->Some i=excluded) in
        let search=Explicit.create_coverability_search ~check ~budget net
          ~initial ~disabled ~certified ~bounds sums ~cache_terms:4_096 in
        match search ~deadline [target,Z.succ value] with
        | Explicit.Covered steps->
          let firings=List.map(fun i->net.transitions.(i).id,Z.one)steps in
          let share=min deadline (Unix.gettimeofday()+.0.5) in
          (match concretize ~check ~deadline:share model marking plans events firings with
           | Some(next,suffix) when Z.gt (S.token_total next target) value ->
             preferred:=excluded;
             Ok(next,suffix)
           | _->Error steps)
        | Explicit.Incomplete | Explicit.Uncoverable -> Error [] in
      let result=match !preferred with
        | Some _ as excluded ->
          (match try_path excluded with Ok _ as result->result | Error _->try_path None)
        | None->try_path None in
      let result=match result with
        | Ok (next,suffix)->Some(next,suffix)
        | Error steps->
          (* Try alternative abstract plans when one requires an
             incompatible color. Prefer removing a preparatory step. *)
          List.rev steps |> List.fold_left(fun choices i->
            if List.mem i choices then choices else choices@[i])[]
          |> List.stable_sort(fun a b->
            Bool.compare (Z.sign(Petri.delta net.transitions.(a) target)>0)
              (Z.sign(Petri.delta net.transitions.(b) target)>0))
          |> List.filteri(fun i _->i<6) |> List.find_map(fun i->
            match try_path (Some i) with Ok(next,suffix)->Some(next,suffix) | Error _->None) in
      match result with
      | Some(next,suffix)->advance next (List.rev_append suffix path)
      | None->None in
    match advance initial (List.rev prefix) with
    | None->None
    | Some(marking,path)->
      let path=List.rev path in
      let reproduced=replay ~check model (S.initial model) path in
      if not(Array.for_all2 (M.Int_map.equal Z.equal) marking.bags reproduced.bags) then
        Status.fail Internal_error "reused colored witness replay diverged";
      Some(reproduced,path)
  with Stop | Planner_budget.Exhausted | Out_of_memory -> None

let increase ~check ~deadline (model:M.t) aggregate initial ~places ~target =
  let exception Stop in
  let check ()=check();if Unix.gettimeofday()>=deadline then raise Stop in
  let total marking=List.fold_left(fun n place->Z.add n (S.token_total marking place))Z.zero places in
  let plans=S.prepare ~check model in
  let candidates=Array.to_list(Array.mapi(fun i (event:Petri.Arcs.transition)->
    let delta=List.fold_left(fun n place->Z.add n (Petri.delta event place))Z.zero places in
    i,delta)aggregate.Petri.Arcs.transitions)
    |> List.filter(fun (_,gain)->Z.sign gain>0)
    |> List.stable_sort(fun (_,left) (_,right)->Z.compare right left) in
  let next marking =
    let exception Found of firing * S.marking in
    try
      List.iter(fun (event,_)->
        let plan=plans.(event) in
        S.each_projected_firing ~check model plan marking (fun env next->
          let binding=List.map(fun variable->variable,env.(variable))plan.event.variables in
          raise(Found({event;binding},next))))candidates;
      None
    with Found(step,marking)->Some(step,marking) in
  let rec search steps marking path =
    check();
    if Z.geq (total marking) target || steps=0 then marking,List.rev path else
    match next marking with
    | None->marking,List.rev path
    | Some(step,marking)->search (steps-1) marking (step::path) in
  try
    let marking,path=search 1_024 initial [] in
    if path=[] then None else
    let reproduced=replay ~check model initial path in
    if not(Array.for_all2 (M.Int_map.equal Z.equal) marking.bags reproduced.bags) then
      Status.fail Internal_error "colored upper-bound witness replay diverged";
    Some(reproduced,path)
  with Stop->None
