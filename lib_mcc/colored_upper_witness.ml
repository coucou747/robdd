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
