open Lib_mcc

let () =
  let net=Petri.{
    places=[|{id="start";initial=Z.one};{id="choice";initial=Z.zero};
             {id="unused";initial=Z.zero};{id="stranded";initial=Z.zero};
             {id="end";initial=Z.zero}|];
    transitions=[|Arcs.transition "enter" [0,Z.one] [1,Z.one];
                  Arcs.transition "stay" [1,Z.one] [1,Z.one];
                  Arcs.transition "finish" [1,Z.one] [4,Z.one];
                  Arcs.transition "blocked" [0,Z.one;2,Z.one] [3,Z.one]|];
    metadata=[]} in
  let check=ignore in
  (match Deadlock_proof.forced_prefix ~check net with
   | Some(Deadlock_proof.Prefix_suffix(["enter"],suffix))->
     assert(Array.map(fun (p:Petri.place)->p.id)suffix.places=[|"choice";"end"|]);
     assert(Array.map(fun (tr:Petri.transition)->tr.id)suffix.transitions=[|"stay";"finish"|]);
     assert(Petri.initial suffix=[|Z.one;Z.zero|])
   | _->assert false);
  let only events={net with transitions=Array.map(Array.get net.transitions)events} in
  assert(Deadlock_proof.forced_prefix ~check (only [|0;1|])=
    Some(Deadlock_proof.Repeating_prefix(["enter";"stay"],1)));
  assert(Deadlock_proof.forced_prefix ~check (only [|0;2|])=
    Some(Deadlock_proof.Terminal_prefix["enter";"finish"]))

let () =
  let open Property in
  let net=Petri.{
    places=[|{id="waiting";initial=Z.one};{id="sending";initial=Z.zero};
             {id="guard";initial=Z.zero}|];
    transitions=[|Arcs.transition "prepare" [0,Z.one] [1,Z.one]|];
    metadata=[]} in
  let bounds p=Some(if p=2 then Z.zero else Z.one) in
  let laws=[Marking_facts.{terms=[0,Z.one;1,Z.one];limit=Z.one;exact=true}] in
  let target=Le(Constant Z.one,Tokens["sending"]) in
  let prove net=Property.projected_eventuality ~check:ignore net ~limits:bounds ~laws target in
  assert(prove net);
  let guarded={net with transitions=[|Petri.Arcs.transition "prepare"
    [0,Z.one;2,Z.one] [1,Z.one;2,Z.one]|]} in
  assert(not(prove guarded));
  let simplify=Property.simplify_ctl ~check:ignore ~eventually_everywhere:(fun f->f=target)Fun.id in
  assert(simplify (Neg(EU(EF target,target)))=False)

let () =
  let check=ignore in
  if State_equation.run ~check "(check-sat)"=["sat"] then begin
    let net return = Petri.{
      places=[|{id="start";initial=Z.one};{id="middle";initial=Z.zero};
               {id="end";initial=Z.zero}|];
      transitions=[|Arcs.transition "advance" [0,Z.one] [1,Z.one];
                    Arcs.transition "finish" [1,Z.one] [return,Z.one]|];
      metadata=[]} in
    let search net =
      let config={Config.defaults with auto_strat=true;exam="ReachabilityDeadlock"} in
      let reduction=Reduction.analyze ~check ~marking_certificates:true net config in
      Deadlock_proof.search_state_equation ~check ~deadline:(Unix.gettimeofday()+.5.) net reduction in
    assert(search (net 0)=(Some Deadlock_proof.State_equation_unsatisfiable,None));
    match search (net 2) with
    | None,Some(["advance";"finish"],[_;_;last])->assert(last=[|Z.zero;Z.zero;Z.one|])
    | _->assert false
  end

let () =
  let total=Z.of_int 2 in
  let net=Petri.{
    places=[|{id="a";initial=total};{id="b";initial=Z.zero};{id="c";initial=Z.zero}|];
    transitions=[|Arcs.transition "ab" [0,Z.one] [1,Z.one];
                  Arcs.transition "bc" [1,Z.one] [2,Z.one];
                  Arcs.transition "ca" [2,Z.one] [0,Z.one]|];
    metadata=[]} in
  assert(Petri.connected_unit_transfers ~check:ignore net=Some total);
  let one_way={net with transitions=Array.sub net.transitions 0 2} in
  assert(Petri.connected_unit_transfers ~check:ignore one_way=None);
  let module B=Robdds.Table.Make(Symbolic.V) in
  let module S=Symbolic.Make(B) in
  let base={Config.defaults with exam="ReachabilityCardinality";workers=1} in
  List.iter(fun config->
    let plan=Symbolic.prepare ~marking_certificates:true net config in
    let model=S.Compile.compile_prepared ~backend:Config.Table plan net config in
    let domain=Option.get(S.Model.token_sum_domain ~check:ignore ~conjoin:B.(&&&) model total) in
    assert(B.equals domain (S.Explore.explore model));
    assert(B.count_exact(S.Model.vars model)domain="6")
  )[base;{base with reduction="none";bounds="uniform";bound=total}]

let () =
  let open Property in
  let net=Petri.{
    places=[|{id="fuel";initial=Z.of_int 2};{id="clock";initial=Z.one}|];
    transitions=[|Arcs.transition "consume" [0,Z.one] [];
      Arcs.transition "tick" [1,Z.one] [1,Z.one]|];metadata=[]} in
  let fuel_empty=Le(Tokens["fuel"],Constant Z.zero) in
  let never_stays_empty=AG(AF(Neg fuel_empty)) in
  let initial=Petri.initial net in
  let once=Petri.fire net.transitions.(0) initial in
  let twice=Petri.fire net.transitions.(0) once in
  let holds=Early_proofs.absorbing_ltl ~check:ignore net in
  assert(holds [|initial;once|] never_stays_empty=None);
  assert(holds [|initial;once;twice|] never_stays_empty=Some false);
  assert(holds [|initial;once;twice|] (AX(AX fuel_empty))=Some true)

let () =
  let open Property in
  let places=Array.init 4(fun i->
    ({Petri.id=(if i mod 2=0 then "idle_" else "busy_")^string_of_int(i/2+1);
      initial=(if i mod 2=0 then Z.one else Z.zero)}:Petri.place)) in
  let events=Array.init 4(fun i->Petri.Arcs.transition ("move_"^string_of_int i)
    [i,Z.one] [(i lxor 1),Z.one]) in
  let net=Petri.{places;transitions=events;metadata=[]} in
  let quotient=List.hd(Population.ctl_quotients ~check:ignore net) in
  assert(Array.length quotient.net.places=2 && Array.length quotient.net.transitions=2);
  let source={id="any_idle";formula=EF(Fireable["move_0";"move_2"])} in
  let mapped=Option.get (Population.map_properties quotient [source]) |>List.hd in
  assert(Population.map_properties quotient [{source with formula=Fireable["move_0"]}]=None);
  let module B=Robdds.Table.Make(Symbolic.V) in
  let module S=Symbolic.Make(B) in
  let module P=Property.Make(B) in
  let config={Config.defaults with bounds="uniform";bound=Z.of_int 2} in
  let answer net formula=P.holds_initial_from_domain ~check:ignore (S.Compile.compile net config) formula in
  assert(answer net source.formula && answer quotient.net mapped.formula)

let () =
  let net=Petri.{places=[|{id="resource";initial=Z.zero}|];transitions=[||];metadata=[]} in
  let facts=Reachability_feedback.create net in
  let generation=ref 0 and open_ids=ref ["00";"04"] and attempts=ref [] in
  let is_empty=Property.Le(Tokens["resource"],Constant Z.zero) in
  let learn formula answer =
    Reachability_feedback.learn_ltl facts formula answer ~remember:(fun _->incr generation;true) in
  learn (Property.EF is_empty) true;
  assert(!generation=0 && Reachability_feedback.reduce ~check:ignore facts=None);
  let publish id=open_ids:=List.filter ((<>)id) !open_ids in
  let missed=Ltl_isolation.schedule ~check:ignore ~deadline:(Unix.gettimeofday()+.5.)
    ~generation:(fun()-> !generation) ~pending:(fun()-> !open_ids)
    ~attempt:(fun ~round ~generation:version ~until:_ id->
      attempts:=(round,id,version)::!attempts;
      match round,id with
      | 1,"00"->
        Ltl_isolation.with_directory(fun directory->
          match Ltl_isolation.supervise ~check:ignore ~deadline:(Unix.gettimeofday()+.0.1)
            ~memory:(16*1024*1024*1024) ~directory
            ["/bin/sh";"-c";"while :; do :; done"] with
          | Error Ltl_isolation.Time->Some Ltl_isolation.Time
          | _->assert false)
      | 1,"04"->learn (Property.AG is_empty) true;publish id;None
      | 2,"00"->
        let reduced,rewrite,_=Option.get(Reachability_feedback.reduce ~check:ignore facts) in
        assert(Array.length reduced.places=0 && rewrite is_empty=Property.True);
        publish id;None
      | _->assert false) in
  assert(missed=[] && List.rev !attempts=[1,"00",0;1,"04",0;2,"00",1])

let () =
  let open Petri in
  let places=Array.mapi(fun i id->{id;initial=(if i<3 then Z.one else Z.zero)})
    [|"active_a";"active_b";"resource";"queued_a";"queued_b";"busy_a";"busy_b"|] in
  let event id pre post =
    let arcs=List.map(fun p->p,Z.one) in
    Arcs.transition id (arcs pre) (arcs post) in
  let requests=[|event "ask_a" [0] [3];event "ask_b" [1] [4];
    event "start_a" [3;2] [5];event "start_b" [4;2] [6]|] in
  let net={places;transitions=Array.append requests
    [|event "finish_a" [5] [0;2];event "finish_b" [6] [1;2]|];metadata=[]} in
  assert(Option.is_some(Deadlock_proof.unit_invariant_cover ~check:ignore net));
  assert(Deadlock_proof.unit_invariant_cover ~check:ignore {net with transitions=requests}=None);
  let split=Array.mapi(fun i id->{id;initial=(if i=0 then Z.one else Z.zero)})
    [|"initial";"work";"done"|] in
  let transition=[|event "fork" [0] [1;2];event "finish" [1] [2]|] in
  assert(match Deadlock_proof.drain_tokens ~check:ignore {net with places=split;transitions=transition} with
    | Some(["fork";"finish"],[_;_;last])->Z.equal last.(2) (Z.of_int 2)
    | _->false)

let () =
  let open Property in
  let simplify=simplify_ctl ~check:ignore Fun.id in
  let firing=Fireable["send"] in
  let recurring=EG firing in
  assert(simplify (EF(And[Neg recurring;AG(And[Deadlock;recurring])]))=False);
  assert(simplify (EF(And[Neg firing;EG(And[Deadlock;firing])]))=False);
  let later=And[Neg firing;EF firing] in
  assert(simplify later=later);
  assert(simplify (AX False)=AX False)

let () =
  let open Property in
  let simplify=simplify_ctl ~canonical_fireability:true ~check:ignore Fun.id in
  let a=EG(Fireable["a";"b"]) and b=EG(Fireable["b";"a";"b"]) in
  assert(simplify(EF(And[Neg(Or[a;Deadlock]);AG b]))=False);
  let prefix complete=Explicit_ctl.make_prefix ~check:ignore
    ~successors:[|[1];[]|] ~complete:[|true;complete|]
    ~atom:(fun i _->Some(i=1)) in
  let atom=Fireable["x"] in
  assert(prefix false (EF atom)=Some true);
  assert(prefix false (AX(AG atom))=None);
  assert(prefix true (AX(AG atom))=Some true);
  assert(prefix true (AX(AF False))=Some false)

let () =
  let net=Petri.{
    places=[|{id="c0";initial=Z.one};{id="c1";initial=Z.zero};
      {id="c2";initial=Z.zero};{id="queue";initial=Z.zero}|];
    transitions=[|Arcs.transition "enter" [0,Z.one] [1,Z.one];
      Arcs.transition "prepare" [1,Z.one] [2,Z.one];
      Arcs.transition "send" [2,Z.one] [0,Z.one;3,Z.one]|];metadata=[]} in
  assert(Explicit.growing_cycle ~check:ignore ~deadline:(Unix.gettimeofday()+.1.)
    net ~event:"send" ~places:[3]=Some([],["enter";"prepare";"send"]))

let () =
  let open Property in
  let net=Petri.{
    places=[|{id="start";initial=Z.one};{id="loop";initial=Z.zero};
      {id="forbidden";initial=Z.zero}|];
    transitions=[|Arcs.transition "enter" [0,Z.one] [1,Z.one];
      Arcs.transition "stay" [1,Z.one] [1,Z.one];
      Arcs.transition "stop" [0,Z.one] [2,Z.one]|];metadata=[]} in
  let eg=EG(Le(Tokens["forbidden"],Constant Z.zero)) in
  let queries=[{id="cycle";formula=eg};{id="or";formula=Or[False;eg]};
    {id="other-markings";formula=AX eg}] in
  let found=Hashtbl.create 4 in
  Early_proofs.ctl_lassos ~check:ignore ~deadline:(Unix.gettimeofday()+.1.) net queries
    (fun id answer witness->Hashtbl.replace found id (answer,witness));
  assert(Hashtbl.find found "cycle"=(true,[["enter";"stay"],1]));
  assert(Hashtbl.mem found "or" && not(Hashtbl.mem found "other-markings"))

let () =
  let net=Petri.{
    places=[|{id="start_1";initial=Z.one};{id="start_2";initial=Z.one};
      {id="end_1";initial=Z.zero};{id="end_2";initial=Z.zero}|];
    transitions=[|Arcs.transition "step_1" [0,Z.one] [2,Z.one];
      Arcs.transition "step_2" [1,Z.one] [3,Z.one]|];metadata=[]} in
  let generators=Pt_observation_symmetry.detect ~check:ignore net in
  assert(List.length generators=1);
  assert(Pt_observation_symmetry.preserving ~check:ignore net [Property.Fireable["step_1"]] generators=[]);
  let generator=Pt_observation_symmetry.preserving ~check:ignore net [Property.Fireable["step_1";"step_2"]] generators in
  let markings,edges=Pt_observation_symmetry.graph ~check:ignore ~limit:8 net generator in
  assert(Array.length markings=3 && edges=[|[1];[2];[]|]);
  let non_sym={net with transitions=[|net.transitions.(0)|]} in
  assert(Pt_observation_symmetry.detect ~check:ignore non_sym=[])

let () =
  let net=Petri.{
    places=[|{id="p0";initial=Z.one};{id="p1";initial=Z.zero};{id="p2";initial=Z.zero};
      {id="budget";initial=Z.one};{id="resource";initial=Z.zero}|];
    transitions=[|Arcs.transition "advance" [0,Z.one] [1,Z.one];
      Arcs.transition "collect" [1,Z.one;3,Z.one] [1,Z.one;4,Z.one];
      Arcs.transition "finish" [1,Z.one] [2,Z.one];
      Arcs.transition "exit" [2,Z.one] []|];metadata=[]} in
  let config={Config.defaults with auto_strat=true;exam="LTLCardinality";workers=1} in
  let reduction=Reduction.analyze net config in
  let phase=Option.get(Phase_domain.detect ~check:ignore net reduction) in
  let group=(Reduction.groups reduction).(phase.group) in
  let slot=Option.get(Array.find_index ((=)0)group.places) in
  assert(List.mem 4 phase.zeros.(slot+1));
  let module B=Robdds.Table.Make(Symbolic.V) in
  let module S=Symbolic.Make(B) in
  let profile={config with auto_strat=false} in
  let plan=Symbolic.prepare net profile in
  let model=S.Compile.compile_prepared ~backend:Config.Table ~automatic:true plan net profile in
  assert(List.mem_assoc "ltl_domain" (S.Diagnostics.constraint_diagnostics model));
  let manual=S.Compile.compile_prepared ~backend:Config.Table plan net profile in
  assert(not(List.mem_assoc "ltl_domain" (S.Diagnostics.constraint_diagnostics manual)));
  let graph=Explicit.explore ~bound:Z.one net in
  Array.iter(fun marking->
    assert(not(B.equals B.f (S.Model.marking model marking))))graph.states

let () =
  let net=Petri.{
    places=[|{id="start";initial=Z.one};{id="left";initial=Z.zero};{id="right";initial=Z.zero}|];
    transitions=[|Arcs.transition "split" [0,Z.one] [1,Z.one;2,Z.one]|];metadata=[]} in
  let probe per_place threshold=State_equation.threshold_marking ~per_place ~check:ignore
    ~deadline:(Unix.gettimeofday()+.2.) (Petri.reduction_net net) [0;1;2] (Z.of_int threshold) in
  assert(probe true 2=State_equation.Excluded);
  assert(probe false 3=State_equation.Excluded);
  assert(probe false 2=State_equation.Candidate [|Z.one|])

let () =
  let open Colored_pnml.Model in
  let sort={name="color";size=2;domain=Enumeration true} in
  let initial=Int_map.(empty |> add 0 Z.one |> add 1 Z.one) in
  let arc place={place;inscription=Number(Z.one,{sort;value=Variable 0})} in
  let event id from into={id;inputs=[arc from];outputs=[arc into];guard=True;variables=[0]} in
  let move=event "move" 0 1 and back=event "back" 1 0 in
  let model={places=[|{id="source";sort;initial};{id="target";sort;initial=Int_map.empty}|];
    events=[|move|];variables=[|sort|]} in
  let graph count model=Option.get(Colored_optimization.exact_graph ~check:ignore
    ~deadline:(Unix.gettimeofday()+.1.) ~count model) in
  let result=graph true model in
  assert(result.orbits=3 && Z.equal result.states (Z.of_int 4));
  assert(Z.equal result.transitions (Z.of_int 4) && Z.equal result.maximum_sum (Z.of_int 2));
  assert(Z.equal result.deadlocks Z.one);
  let answers=Hashtbl.create 4 in
  let queries=Property.[{id="next";formula=AX(Fireable["move"])};
    {id="until";formula=AU(Fireable["move"],Deadlock)};
    {id="deadlock";formula=EG(Fireable["move"])}] in
  Colored_ctl_symmetry.prove ~check:ignore ~deadline:(Unix.gettimeofday()+.1.)
    model queries (fun id value orbits->assert(orbits=3);Hashtbl.add answers id value);
  let concrete=Explicit_ctl.make_csr ~check:ignore [|0;2;3;4;4|] [|1;2;3;3|]
    ~atom:(fun i _->i<>3) in
  List.iter(fun (p:Property.t)->assert(Hashtbl.find answers p.id=(concrete p.formula).(0)))queries;
  let constant={sort;value=Constant 0} in
  let asymmetric={model with events=[|{move with inputs=[{place=0;inscription=Number(Z.one,constant)}]}|]} in
  assert(not(Colored_ctl_symmetry.certify_swap ~check:ignore asymmetric sort 0 1));
  let maxima=Hashtbl.create 2 in
  Colored_input.state_space_maxima ~check:ignore ~deadline:(Unix.gettimeofday()+.3.)
    ~publish:(Hashtbl.replace maxima) Config.defaults model;
  assert(Hashtbl.find maxima "max_token_per_marking"=result.maximum_sum);
  assert((graph false model).liveness=Some false);
  let cycle={model with events=[|move;back|]} in
  assert((graph false cycle).liveness=Some true);
  let places=Array.copy cycle.places in
  places.(0)<-{places.(0) with initial=Int_map.singleton 0 Z.one};
  let red_cycle={cycle with places} in
  assert((graph false red_cycle).liveness=Some true);
  let impossible={back with guard=Compare(Ne,constant,constant)} in
  assert((graph false {red_cycle with events=[|move;impossible|]}).liveness=Some false);
  assert((graph false {red_cycle with events=[||]}).liveness=Some true);
  let empty=Array.map(fun (place:place)->{place with initial=Int_map.empty})places in
  assert((graph false {red_cycle with places=empty}).liveness=Some false)

let () =
  let open Property in
  let net=Petri.{
    places=[|{id="ready";initial=Z.one};{id="spent";initial=Z.zero}|];
    transitions=[|Arcs.transition "consume" [0,Z.one] [1,Z.one];
                  Arcs.transition "stay" [] []|];metadata=[]} in
  let reduction=Reduction.analyze net Config.defaults in
  let simplify=simplify_reachable ~ctl:true ~check:ignore net reduction in
  let enabled=AG(Fireable["consume"]) in
  assert(simplify enabled=False);
  assert(simplify (AG(Fireable["consume";"stay"]))=AG(Fireable["consume";"stay"]));
  assert(simplify_reachable ~check:ignore net reduction enabled=enabled);
  let prefer=Early_proofs.fireability_preference ~check:ignore net (Neg(Fireable["consume"])) in
  let initial=Petri.initial net in
  assert(prefer net.transitions.(0) initial);
  assert(not(prefer net.transitions.(1) initial));
  let proved=Explicit.upper_bound_witnesses ~check:ignore ~on_result:(fun _ _->())
    net reduction ["total",["ready";"spent"];"weighted",["ready";"ready";"spent"]] in
  assert(List.assoc "total" proved=(Z.one,[]));
  assert(List.assoc "weighted" proved=(Z.of_int 2,[]))

let () =
  let open Property in
  let check=ignore in
  let net=Petri.{
    places=[|{id="fuel";initial=Z.one};{id="out";initial=Z.zero}|];
    transitions=[|Arcs.transition "grow" [0,Z.one] [1,Z.of_int 3]|];
    metadata=[]} in
  let initial=Petri.initial net in
  let terminal=Petri.fire net.transitions.(0) initial in
  let holds markings loop formula=Early_proofs.ltl_holds ~check net markings loop formula in
  let has_output=Le(Constant Z.one,Tokens["out"]) in
  assert(holds [|initial;terminal|] 1 (AX(AG has_output)));
  assert(holds [|initial;terminal|] 1 (AU(Neg has_output,has_output)));
  assert(not(holds [|initial;terminal|] 1 (AG(AF(Neg has_output)))));
  assert(holds [|terminal|] 0 (AX Deadlock));
  let answers=ref [] in
  let queries=[{id="initial";formula=EF(Neg has_output)};
               {id="needs_a_step";formula=Neg(EX(EF(Neg has_output)))};
               {id="real_step";formula=Neg(EX(EF has_output))}] in
  let observe,_=Early_proofs.observer ~check ~compile:(concrete_predicate net)
    ~publish:(fun id answer _->answers:=(id,answer)::!answers)queries in
  observe 0 initial [];
  assert(!answers=["initial",true]);
  observe 1 terminal ["grow"];
  assert(!answers=["real_step",false;"initial",true]);
  assert(Early_proofs.total_bound ~check net=Some(Z.of_int 3));
  let metrics=Hashtbl.create 2 in
  Early_proofs.state_space ~check ~deadline:(Unix.gettimeofday()+.5.) net Config.defaults
    ~on_total:ignore (Hashtbl.replace metrics);
  assert(Hashtbl.find metrics "max_token_per_marking"=Z.of_int 3);
  assert(Early_proofs.group_targets ~live:false net (Some(EF(Fireable["grow";"binding"])))=
    Some[["grow";"binding"]]);
  let impossible=Le(Constant(Z.of_int 4),Tokens["fuel";"out"]) in
  let feedback=Reachability_feedback.create net in
  Reachability_feedback.forbid feedback impossible;
  assert(Reachability_feedback.certified_bounds feedback=["fuel",Z.of_int 3;"out",Z.of_int 3])

let () =
  let path=Filename.temp_file "mcc-early-proofs" ".json" in
  Sys.remove path;
  Unix.mkdir path 0o700;
  let name=Filename.concat path "partial-result.json" in
  Fun.protect ~finally:(fun()->
    Unix.putenv "MCC_RUN_DIR" "";
    Progress.start_answers [];
    if Sys.file_exists name then Sys.remove name;
    Unix.rmdir path) (fun()->
    Unix.putenv "MCC_RUN_DIR" path;
    Progress.start_answers ["model_sha256",`String "original-model"];
    (try
      Progress.verdict("negative",`Bool false);
      Progress.exact_metric "max_token_per_marking" (`String "3");
      raise Early_proofs.Budget
     with Early_proofs.Budget->());
    let open Yojson.Safe.Util in
    let record=Yojson.Safe.from_file name in
    assert(member "model_sha256" record=`String "original-model");
    let result=member "result" record in
    assert(member "negative" (member "verdicts" result)=`Bool false);
    assert(member "max_token_per_marking" result=`String "3"))

let () =
  let path=Filename.temp_file "mcc-early-ltl" ".xml" in
  Fun.protect ~finally:(fun()->Sys.remove path) (fun()->
    let xml={|
<property-set>
  <property><id>blocked</id><formula><all-paths><next><deadlock/></next></all-paths></formula></property>
  <property><id>eventually_blocked</id><formula><all-paths><finally><deadlock/></finally></all-paths></formula></property>
  <property><id>constant</id><formula><all-paths><globally><true/></globally></all-paths></formula></property>
</property-set>
|} in
    Out_channel.with_open_text path (fun ch->output_string ch xml);
    let net=Petri.{places=[||];transitions=[|Arcs.transition "loop" [] []|];metadata=[]} in
    let answers=Hashtbl.create 3 in
    Early_proofs.within ~check:ignore ~start:(Unix.gettimeofday()) Config.defaults (fun check deadline->
      Early_proofs.ltl ~check ~deadline net Config.defaults path ~on_input:(fun count->assert(count=3))
        (fun id answer witness->Hashtbl.replace answers id (answer,witness)));
    assert(Hashtbl.find answers "blocked"=(false,Some(["loop"],0)));
    assert(Hashtbl.find answers "eventually_blocked"=(false,Some(["loop"],0)));
    assert(Hashtbl.find answers "constant"=(true,None)))

let () =
  let open Property in
  let net=Petri.{
    places=[|{id="ready";initial=Z.one};{id="done";initial=Z.zero}|];
    transitions=[|Arcs.transition "advance" [0,Z.one] [1,Z.one]|];
    metadata=[]} in
  let ready=Fireable["advance"] and done_=Le(Constant Z.one,Tokens["done"]) in
  let results=Hashtbl.create 5 in
  let queries=[
    {id="mixed_invariant";formula=AG(And[EX(EF ready);ready])};
    {id="conjuncts";formula=And[EF ready;EF done_]};
    {id="unresolved_universal";formula=AG(AF ready)};
    {id="until_refuted";formula=AU(done_,False)};
    {id="not_yet";formula=AX ready}] in
  let observe,_=Early_proofs.observer ~check:ignore ~compile:(concrete_predicate net)
    ~publish:(fun id answer _->Hashtbl.add results id answer)queries in
  let m=Petri.initial net in
  observe 0 m [];
  assert(Hashtbl.find results "until_refuted"=false);
  assert(not(Hashtbl.mem results "mixed_invariant"));
  observe 1 (Petri.fire net.transitions.(0) m) ["advance"];
  assert(Hashtbl.find results "mixed_invariant"=false);
  assert(Hashtbl.find results "conjuncts"=true);
  assert(not(Hashtbl.mem results "unresolved_universal"));
  assert(not(Hashtbl.mem results "not_yet"));
  let phase=Option.get(Early_proofs.initial_phase ~check:ignore net) in
  assert(phase.entry="advance");
  assert(phase.separator="ready");
  assert(Array.length phase.after.transitions=0);
  assert(Petri.initial phase.after=[|Z.zero;Z.one|]);
  let replenishes=Petri.Arcs.transition "return" [1,Z.one] [0,Z.one] in
  assert(Early_proofs.initial_phase ~check:ignore
    {net with transitions=Array.append net.transitions [|replenishes|]}=None)

let () =
  let open Property in
  let net=Petri.{
    places=[|{id="visible";initial=Z.zero};{id="hidden";initial=Z.zero}|];
    transitions=[|Arcs.transition "gated" [1,Z.one] [0,Z.one]|];
    metadata=[]} in
  let bounds=[|Some Z.one;None|] in
  let label=Le(Constant Z.one,Tokens["visible"]) in
  let labels,edges,count=Ltl.projection ~check:ignore ~bounds net [label] in
  assert(count=2 && labels.(0)=[|false|] && labels.(1)=[|true|]);
  assert(edges.(0)=[0;1] && edges.(1)=[1]);
  let automaton guard accepting=`Assoc [
     "start",`Int 0;"accepting",`List(List.map(fun n->`Int n)accepting);
     "edges",`List[`List[`List[guard;`Int 0]]]] in
  let ap=`List[`String "ap";`String "p0"] in
  assert(Ltl.projection_accepts ~check:ignore labels edges
    (automaton (`List[`String "not";ap]) [0]));
  assert(not(Ltl.projection_accepts ~check:ignore labels edges (automaton ap [0])));
  let accept_after_one=`Assoc[
    "start",`Int 0;"accepting",`List[`Int 1];
    "edges",`List[`List[`List[`List[`String "constant";`Bool true];`Int 1]];
                   `List[`List[ap;`Int 1]]]] in
  assert(Ltl.projection_accepts ~check:ignore labels edges accept_after_one)

let () =
  let path=Filename.temp_file "mcc-state-space-phase" ".pnml" in
  Fun.protect ~finally:(fun()->Sys.remove path) (fun()->
    let pnml={|
<pnml xmlns="http://www.pnml.org/version-2009/grammar/pnml">
 <net id="phase" type="http://www.pnml.org/version-2009/grammar/ptnet">
  <page id="p">
   <place id="initial"><initialMarking><text>1</text></initialMarking></place>
   <place id="running"/>
   <transition id="enter"/><transition id="loop"/><transition id="other_loop"/>
   <arc id="a0" source="initial" target="enter"/>
   <arc id="a1" source="enter" target="running"/>
   <arc id="a2" source="running" target="loop"/>
   <arc id="a3" source="loop" target="running"/>
   <arc id="a4" source="running" target="other_loop"/>
   <arc id="a5" source="other_loop" target="running"/>
  </page>
 </net>
</pnml>
|} in
    Out_channel.with_open_text path (fun ch->output_string ch pnml);
    let config={Config.defaults with auto_strat=true;workers=1} in
    let result=Solver.run_pt path config in
    let open Yojson.Safe.Util in
    assert(member "initial_phase" result |> member "entry_transition" = `String "enter");
    assert(member "states" result=`String "2");
    assert(member "transitions" result=`String "3");
    assert(member "max_token_per_marking" result=`String "1");
    assert(member "max_token_in_place" result=`String "1"))

let () =
  let open Property in
  let check=ignore in
  let make_place id count=Petri.{id;initial=Z.of_int count} in
  let t id pre post=Petri.Arcs.transition id
    (List.map(fun p->p,Z.one)pre)(List.map(fun p->p,Z.one)post) in
  let net=Petri.{
    places=[|make_place "seed" 1;make_place "p" 0;make_place "fuel" 1;make_place "q" 0|];
    transitions=[|t "start" [0] [1];t "produce" [1;2] [1;3];t "impossible" [0;3] [0;3]|];
    metadata=[]} in
  let config={Config.defaults with auto_strat=true;workers=1;relation="local";
    strategy="bfs-frontier";exam="CTLCardinality";requests_ast=false} in
  let forbidden=Neg(Le(Tokens["seed";"q"],Constant Z.one)) in
  let facts=Reachability_feedback.create net in
  let demands=Reachability_feedback.demands ~check ~transition:(Property.transition_lookup net) facts forbidden
    |> Option.get in
  assert(List.sort compare demands=List.sort compare [[0,Z.of_int 2];[0,Z.one;3,Z.one];[3,Z.of_int 2]]);
  let reduction=Reduction.analyze ~check net config in
  let budget=Planner_budget.create ~timeout:2. in
  let cover=Explicit.create_coverability_search ~check ~budget net
    ~disabled:(Reduction.disabled_transitions reduction) ~initial:(Petri.initial net)
    ~certified:(Reduction.certified reduction) ~bounds:(Reduction.bounds reduction)
    (Reduction.reachable_sums reduction) ~cache_terms:512 in
  assert(List.for_all(fun demand->cover ~deadline:(Unix.gettimeofday()+.1.) demand=Explicit.Uncoverable)demands);
  Reachability_feedback.forbid facts forbidden;
  assert(Reachability_feedback.simplify facts (Le(Tokens["seed";"q"],Constant Z.one))=True);
  let constraints=Reachability_feedback.invariants facts Fun.id |>
    List.filter_map(Property.marking_constraint ~check net) in
  let module B=Robdds.Table.Make(Symbolic.V) in
  let module S=Symbolic.Make(B) in
  let module P=Property.Make(B) in
  let plan=Symbolic.prepare ~check net config in
  let compile constraints=S.Compile.compile_prepared ~check ~constraints ~backend:Config.Table plan net config in
  let before=compile [] and after=compile constraints in
  let diagnostics=S.Diagnostics.constraint_diagnostics after in
  let count model states=B.count_exact (S.Model.vars model) states in
  assert(List.assoc "domain_factors" diagnostics=`Int 1);
  assert(List.assoc "disabled_events" diagnostics=`Int 1);
  assert(count before (S.Model.domain before)="4");
  assert(count after (S.Model.domain after)="3");
  let states_before=S.Explore.explore ~check before and states_after=S.Explore.explore ~check after in
  assert(count before states_before="3" && B.equals states_before states_after);
  let implication=Or[Neg(Le(Constant Z.one,Tokens["q"]));Le(Constant Z.one,Tokens["p"])] in
  let implied=compile [Option.get(Property.marking_constraint ~check net implication)] in
  assert(B.equals (S.Model.domain implied) (S.Model.domain after));
  let formulas=[EF(Fireable["impossible"]),false;AG(Neg(Fireable["impossible"])),true;
    EX(EX(Le(Constant Z.one,Tokens["q"]))),true;AG(EF(Le(Constant Z.one,Tokens["q"]))),true] in
  List.iter(fun (f,expected)->
    let a=P.holds_initial_from_domain ~check before f
    and b=P.holds_initial_from_domain ~check after f in
    assert(a=expected && b=expected))formulas

let () =
  let place i=({Petri.id=string_of_int i;initial=if i=0 then Z.one else Z.zero}:Petri.place) in
  let event id pre post=
    let arcs=List.map(fun p->p,Z.one) in
    Petri.Arcs.transition id (arcs pre) (arcs post) in
  let net=Petri.{
    places=Array.init 9 place;
    transitions=[|
      event "boot" [0] [1;2];
      event "split" [1] [5;7];
      event "return_b" [3] [2];
      event "return_c" [4] [2];
      event "return_left" [6] [5];
      event "return_right" [8] [7];
      event "first_sync" [2;5] [3;6];
      event "second_sync" [3;7] [4;8]
    |];
    metadata=[]} in
  let witness=Option.get(Stable_marking.prove ~check:ignore net) in
  assert(witness.startup=["boot";"split"]);
  assert(witness.groups=3 && witness.triples>0);
  let unreachable={net with transitions=Array.sub net.transitions 0 7} in
  assert(Stable_marking.prove ~check:ignore unreachable=None);
  let weighted=Array.copy net.transitions in
  weighted.(7)<-Petri.Arcs.transition "weighted_sync" [3,Z.one;7,Z.of_int 2] [4,Z.one;8,Z.one];
  assert(Stable_marking.prove ~check:ignore {net with transitions=weighted}=None);
  let graph=Explicit.explore ~bound:Z.one net in
  assert(Array.for_all Fun.id (Array.mapi(fun p (place:Petri.place)->
    Array.exists(fun marking->not(Z.equal marking.(p) place.initial))graph.states)net.places))

let () =
  let open Property in
  let check=ignore in
  let buffer j=3*j and reservoir j=3*j+1 and spare j=3*j+2 in
  let ready j=9+2*j and busy j=10+2*j in
  let p i=
    let n=if List.mem i [buffer 0;reservoir 1;reservoir 2;ready 0;ready 1;ready 2]
      then Z.one else Z.zero in
    ({Petri.id=string_of_int i;initial=n}:Petri.place) in
  let event id pre post=
    let arcs=List.map(fun p->p,Z.one) in
    Petri.Arcs.transition id (arcs pre) (arcs post) in
  let net=Petri.{
    places=Array.init 15 p;
    transitions=List.init 3 (fun j->
      let next=(j+1) mod 3 and id=string_of_int j in
      [event ("send"^id) [buffer j;ready j] [reservoir j;busy j];
       event ("receive"^id) [reservoir next;busy j] [buffer next;ready j];
       event ("spill"^id) [reservoir j] [spare j]])
      |>List.concat |>Array.of_list;
    metadata=[]} in
  let structure=Ltl_structure.analyze ~check net in
  assert(List.length structure.sums=6);
  assert(Array.for_all ((=) (Some Z.one))structure.bounds);
  let init=Petri.initial net in
  let cycles=Ltl_circuits.discover ~check net structure in
  let cycle=List.find (fun (c:Ltl_circuits.cycle)->List.length c.events=6)cycles in
  let finish=List.fold_left(fun m e->
    let tr=net.transitions.(e) in assert(Petri.enabled tr m);Petri.fire tr m)init cycle.events in
  assert(finish=init);
  let has i=Le(Constant Z.one,Tokens[string_of_int i]) in
  let formula=AG(has (buffer 0)) in
  let answers=ref [] in
  Early_proofs.short_ltl_witnesses ~check ~deadline:(Unix.gettimeofday()+.1.)
    net structure [{id="always_marked";formula}]
    (fun id answer witness->answers:=(id,answer,witness)::!answers);
  assert(match !answers with [("always_marked",false,Some(_,0))]->true | _->false);
  let _,_,with_bounds=Ltl.projection ~check ~bounds:structure.bounds net
    [has (buffer 0);has (spare 0)] in
  let _,_,with_sums=Ltl.projection ~check ~bounds:structure.bounds ~sums:structure.sums net
    [has (buffer 0);has (spare 0)] in
  assert(with_bounds=4 && with_sums=3);
  let holds=Early_proofs.ltl_prefix
    ~simplify:(Ltl_structure.simplify_atoms ~check net structure)
    ~concrete:(Property.concrete_predicate net) (AF(Neg(AX(has (buffer 0))))) in
  assert(holds [|init|]=None);
  assert(holds [|init;Petri.fire net.transitions.(0) init|]=Some true)

let () =
  let open Property in
  let place i=
    ({Petri.id=string_of_int i;initial=if List.mem i [0;1;2] then Z.one else Z.zero}:Petri.place) in
  let event id pre post=
    Petri.Arcs.transition id (List.map(fun p->p,Z.one)pre) (List.map(fun p->p,Z.one)post) in
  let dormant=Array.init 40 (fun i->event ("guarded"^string_of_int i) [3+i] [0]) in
  let net=Petri.{
    places=Array.init 43 place;
    transitions=Array.append dormant [|
      event "left" [0] [];event "right" [1] [];event "cycle" [2] [2]
    |];
    metadata=[]} in
  let nonempty i=Le(Constant Z.one,Tokens[string_of_int i]) in
  let f=AX(AX(Or[nonempty 0;nonempty 1])) in
  let proof=ref None in
  let check=ignore in
  let structure=Ltl_structure.analyze ~check net in
  Early_proofs.short_ltl_witnesses ~check ~deadline:(Unix.gettimeofday()+.1.)
    net structure [{id="two_steps";formula=f}]
    (fun _ answer witness->if not answer then proof:=witness);
  assert(!proof=Some(["left";"right";"cycle"],2))

let () =
  let open Property in
  let check=ignore in
  let ring_size=7 in
  let ring=List.init ring_size (fun i->"move"^string_of_int i) in
  let net ~setup ~fuel =
    let place i=
      let tokens=match i with
        | 0->if setup then 1 else 0
        | 1->if setup then 0 else 1
        | 2->fuel
        | 4->1
        | _->0 in
      ({Petri.id=string_of_int i;initial=Z.of_int tokens}:Petri.place) in
    let arcs=List.map(fun (p,n)->p,Z.of_int n) in
    let event id pre post=Petri.Arcs.transition id (arcs pre) (arcs post) in
    let moves=List.mapi(fun i id->
      event id [3,2;4+i,1] [3,2;4+((i+1) mod ring_size),1])ring in
    Petri.{places=Array.init (4+ring_size) place;
      transitions=Array.of_list
        (event "enable" [0,1] [1,1] :: event "produce" [1,1;2,1] [1,1;3,1] :: moves);
      metadata=[]} in
  let high=Le(Constant(Z.of_int 2),Tokens["3"]) in
  let pending=[
    {id="never_high";formula=AG(Neg high)};
    {id="until";formula=Neg(AU(Neg high,And[high;AX high]))};
    {id="first_step";formula=AX(Neg high)}] in
  let search net =
    let structure=Ltl_structure.analyze ~check net in
    let simplify=Ltl_structure.simplify_atoms ~check net structure in
    let verdicts=ref [] in
    Early_proofs.targeted_ltl_witnesses ~check ~simplify net structure pending
      (fun ~check path markings loop->
        List.iter(fun (property:Property.t)->
          if not(Early_proofs.ltl_holds ~check net markings loop property.formula) then
            verdicts:=(property.id,path,loop)::!verdicts)pending);
    !verdicts in
  List.iter(fun setup->
    let model=net ~setup ~fuel:2 in
    let prefix=(if setup then ["enable"] else [])@["produce";"produce"] in
    let path=prefix@ring and loop=List.length prefix in
    assert(search model=[("until",path,loop);("never_high",path,loop)]);
    let replay model path=Early_proofs.replay_ltl_cycle ~check model ~loop (List.map Option.some path) in
    assert(Option.is_some(replay model path));
    assert(replay model (List.take (List.length path-1) path)=None);
    let blocked=net ~setup ~fuel:1 in
    assert(replay blocked path=None);
    assert(search blocked=[])) [false;true]

let () =
  let open Property in
  let check=ignore in
  let place id count=({Petri.id;initial=Z.of_int count}:Petri.place) in
  let arcs=List.map(fun (p,n)->p,Z.of_int n) in
  let event id pre post=Petri.Arcs.transition id (arcs pre) (arcs post) in
  let net=Petri.{
    places=[|place "left" 1;place "right" 0;place "frozen" 0|];
    transitions=[|
      event "move" [0,1] [1,1];
      event "return" [1,1] [0,1];
      event "needs_both" [0,1;1,1] [0,1;1,1;2,1];
      event "cascade" [2,1] [];
      event "wait" [] [];
      event "guarded_wait" [0,1] [0,1]
    |];metadata=[]} in
  let config={Config.defaults with auto_strat=true;bounds="certified"} in
  let profile,plan,_=Auto_strategy.prepare ~check net {config with exam="CTLFireability"} in
  assert(not profile.auto_strat);
  let reduction=match plan with Symbolic.Reduced(reduction,_,_)->reduction | _->assert false in
  assert(Reduction.marking_sums reduction<>[]);
  if Reduction.disabled_transitions reduction<>[|false;false;true;true;false;false|] then
    failwith (Yojson.Safe.to_string (Reduction.to_json net reduction));
  assert((Reduction.constants reduction).(2)=Some Z.zero);
  assert((Reduction.transition_representative reduction).(5)=4);
  let simplify=Property.simplify_reachable ~ctl:true ~check net reduction in
  assert(simplify (And[Fireable["move"];Fireable["return"]])=False);
  assert(simplify (Fireable["needs_both";"return"])=Fireable["return"]);
  let guards=Property.concrete_predicate net (Fireable["guarded_wait"]) in
  assert(guards [|Z.one;Z.zero;Z.zero|] && not(guards [|Z.zero;Z.one;Z.zero|]));
  let net=Petri.{
    places=[|place "capacity" 100;place "resource" 0;place "phase" 1|];
    transitions=[|event "compute" [0,1;2,1] [1,1;2,1]|];metadata=[]} in
  let comparison=Le(Tokens["phase"],Tokens["capacity"]) in
  let formula=And[AF comparison;AG comparison] in
  let structure=Ltl_structure.analyze ~check net in
  let simplify=Ltl_structure.simplify_atoms ~check net structure in
  let replies=ref [] in
  let on_prefix path trace=
    let concrete=Property.concrete_predicate net in
    if Early_proofs.ltl_prefix ~simplify ~concrete formula trace=Some false then
      replies:=path::!replies in
  Early_proofs.targeted_ltl_witnesses ~check ~simplify ~on_prefix net structure
    [{id="safety";formula}](fun ~check:_ _ _ _->());
  assert(!replies=[List.init 100 (fun _->"compute")]);
  let law=Marking_facts.{terms=[0,Z.one;1,Z.of_int 2];limit=Z.of_int 100;exact=true} in
  let expression=Z.of_int (-100),law.terms in
  assert(Marking_facts.rewrite_linear ~bounds:[|Z.of_int 100;Z.of_int 50|] [law] expression
    =(Z.zero,[]))

let () =
  let open Property in
  let check=ignore in
  let place id count=({Petri.id;initial=Z.of_int count}:Petri.place) in
  let event id pre post=
    let arcs=List.map(fun p->p,Z.one) in
    Petri.Arcs.transition id (arcs pre) (arcs post) in
  let net=Petri.{
    places=[|place "start" 1;place "gate" 0;place "goal" 0;
      place "unobserved" 0;place "unrelated" 1;place "unused" 0|];
    transitions=[|event "enable" [0] [1];event "advance" [1] [2;3];
      event "read_goal" [2] [2];event "unrelated_loop" [4] [4]|];
    metadata=[]} in
  let analysis=Property_cone.create ~check net in
  let formula=And[Fireable["read_goal"];Le(Constant Z.one,Tokens["goal"])] in
  let key=Option.get(Property_cone.support ~check analysis formula) in
  assert(key=([0;1;2],[0;1;2]));
  let projected=Property_cone.project analysis key in
  let actual net=
    let graph=Explicit.explore ~bound:Z.one net in
    Array.exists(Property.concrete_predicate net formula)graph.states in
  assert(actual projected && actual net);
  assert((projected.transitions.(1)).post=[2,Z.one]);
  let impossible=And[Fireable["advance"];Neg(Fireable["read_goal"])] in
  let encode=Property.state_equation_goals ~check net in
  assert(encode impossible=Some "(and (>= p1 1) (<= p2 0))")

let () =
  let net=Petri.{
    places=[|{id="p";initial=Z.of_int 3}|];
    transitions=[|Arcs.transition "consume" [0,Z.one] []|];metadata=[]} in
  let config={Config.defaults with workers=1} in
  let plan=Symbolic.prepare net config in
  let module B=Robdds.Table.Make(Symbolic.V) in
  let module S=Symbolic.Make(B) in
  let model=S.Compile.compile_prepared ~backend:Config.Table ~defer_event_relations:true plan net config in
  let event=(S.Model.events model).(0) in
  assert(not(Symbolic.Deferred.is_val(S.Model.event_relation event)));
  assert(B.equals B.f (S.Image.image model event B.f));
  assert(B.equals B.f (S.Image.preimage model event B.f));
  assert(not(Symbolic.Deferred.is_val(S.Model.event_relation event)));
  assert(not(B.equals B.f (S.Image.image model event (S.Model.initial model))));
  assert(Symbolic.Deferred.is_val(S.Model.event_relation event))

let () =
  let exception Probe_expired in
  let interrupted=ref false in
  let module Table=Robdds.Table.Make(Symbolic.V) in
  let module B=struct
    include Table
    let conj terms=if !interrupted then raise Probe_expired else Table.conj terms
  end in
  let module S=Symbolic.Make(B) in
  let net=Petri.{
    places=[|{id="p";initial=Z.of_int 3}|];
    transitions=[|Arcs.transition "consume" [0,Z.one] []|];metadata=[]} in
  let config={Config.defaults with workers=1} in
  let plan=Symbolic.prepare net config in
  let model=S.Compile.compile_prepared ~backend:Config.Table plan net config in
  interrupted:=true;
  (match S.Model.domain model with
   | _->assert false
   | exception Probe_expired->());
  interrupted:=false;
  assert(not(B.equals B.f (B.(&&&) (S.Model.initial model) (S.Model.domain model))))

let () =
  let open Property in
  let check=ignore in
  let places=Array.mapi(fun i id->Petri.{id;initial=if i=0 then Z.one else Z.zero})
    [|"start";"violated";"ready";"waiting"|] in
  let event id pre post=
    let arcs=List.map(fun p->p,Z.one) in
    Petri.Arcs.transition id (arcs pre) (arcs post) in
  let net=Petri.{places;transitions=[|
    event "breach" [0] [1;2];
    event "cycle_a" [2] [3];event "cycle_b" [3] [2]
  |];metadata=[]} in
  let formula=AG(AF(Le(Tokens["violated"],Constant Z.zero))) in
  let structure=Ltl_structure.analyze ~check net in
  let witness=ref None in
  Early_proofs.ltl_recurrence_witnesses ~check ~deadline:(Unix.gettimeofday()+.1.)
    net structure [{id="recurrence";formula}] (fun ~check path markings loop->
      assert(not(Early_proofs.ltl_holds ~check net markings loop formula));
      witness:=Some(path,loop));
  let path,loop=Option.get !witness in
  assert(loop=1 && List.hd path="breach");
  assert(Option.is_some(Early_proofs.replay_ltl_cycle ~check net ~loop (List.map Option.some path)))

let () =
  let open Property in
  let places=Array.mapi(fun i id->Petri.{id;initial=if i<3 then Z.one else Z.zero})
    [|"a";"b";"c";"done_a";"done_b";"done_c"|] in
  let transitions=Array.init 3 (fun i->
    Petri.Arcs.transition ("complete"^string_of_int i) [i,Z.one] [i+3,Z.one]) in
  let net=Petri.{places;transitions;metadata=[]} in
  let all=EF(Le(Constant Z.one,Tokens["done_a";"done_b";"done_c"])) in
  let distinction=EF(Le(Tokens["done_a";"done_b"],Tokens["done_c"])) in
  match Population.ctl_plan ~check:ignore ~cardinality:true net
    [{id="all";formula=all};{id="split";formula=distinction}] with
  | [(whole,[_]);(partial,[_])]->
    assert(Array.length whole.net.transitions=1);
    assert(Array.length partial.net.transitions=2);
    assert(Population.map_properties ~check:ignore whole [{id="split";formula=distinction}]=None)
  | _->failwith "CTL cardinality quotient must retain distinct coefficients"

let () =
  let count=4 in
  let places=Array.init (2*count) (fun i->
    let id=Printf.sprintf "Node%d%s" (i mod count) (if i<count then "Ready" else "Done") in
    Petri.{id;initial=if i<count then Z.one else Z.zero}) in
  let mutex=Array.length places in
  let mailbox i j=mutex+1+i*count+j in
  let mailboxes=Array.init (count*count) (fun k->
    Petri.{id=Printf.sprintf "Node%dMail%d" (k/count) (k mod count);initial=Z.zero}) in
  let places=Array.concat [places;[|Petri.{id="mutex";initial=Z.one}|];mailboxes] in
  let transitions=List.init (count*count) Fun.id |> List.concat_map(fun k->
    let i=k/count and j=k mod count in
    if i=j then [] else [
      Petri.Arcs.transition (Printf.sprintf "join_%d_%d" i j)
        [i,Z.one;j,Z.one;mutex,Z.one] [i+count,Z.one;j,Z.one;mailbox i j,Z.one];
      Petri.Arcs.transition (Printf.sprintf "receive_%d_%d" i j)
        [mailbox i j,Z.one] [mutex,Z.one];
    ]) |> Array.of_list in
  let net=Petri.{places;transitions;metadata=[]} in
  let group=Option.get(Grid_symmetry.coupled_population ~check:ignore net) in
  assert(List.length group.permutations=count);
  let generator=List.hd group.generators in
  for i=0 to count-1 do
    for j=0 to count-1 do
      assert(generator.(mailbox i j)=mailbox generator.(i) generator.(j))
    done
  done;
  let orbits=Grid_symmetry.certified_place_orbits ~check:ignore
    ~deadline:0. ~group net in
  let seed=mailbox 0 1 in
  let members=orbits.(seed) in
  assert(List.length members=count);
  assert(List.mem generator.(seed) members);
  assert(not(List.mem (mailbox 0 2) members));
  let floors=Array.make (Array.length places) Z.one in
  let violation=Bound.{place=seed;previous=Z.one;required=Z.of_int 2;certified=false} in
  let next,propagated=Bound.expand_floors ~check:ignore
    ~orbit:(Array.get orbits) floors [violation] in
  assert(List.length propagated=count-1);
  Array.iteri(fun p floor->
    assert(Z.equal floor (if List.mem p members then Z.of_int 2 else Z.one)))next;
  assert(Array.for_all (Z.equal Z.one) floors);
  let second=generator.(seed) in
  let next,propagated=Bound.expand_floors ~check:ignore
    ~orbit:(Array.get orbits) next
    [violation;{violation with place=second;previous=Z.of_int 2;required=Z.of_int 3}] in
  assert(List.length propagated=count-2);
  assert(List.for_all(fun p->Z.equal next.(p) (Z.of_int 4))members);
  let explicit=Explicit.explore ~bound:Z.one net in
  let edges=Array.fold_left(fun n outgoing->n+List.length outgoing)0 explicit.edges in
  match Grid_symmetry.explore ~check:ignore ~deadline:(Unix.gettimeofday()+.1.) ~limit:64
    ~stop_at_deadlock:false (Grid_symmetry.metrics ()) group net with
  | Grid_symmetry.Complete summary->
    assert(Z.equal summary.markings (Z.of_int(Array.length explicit.states)));
    assert(Z.equal summary.firings (Z.of_int edges))
  | _->failwith "the cyclic quotient must preserve counts for synchronized processes"

let () =
  let places=Array.map(fun (id,n)->Petri.{id;initial=Z.of_int n})
    [|"start_a",1;"end_a",0;"start_b",1;"end_b",0;"start_c",2;"end_c",0|] in
  let transitions=Array.init 3(fun i->
    Petri.Arcs.transition ("move"^string_of_int i) [2*i,Z.one] [2*i+1,Z.one]) in
  let net=Petri.{places;transitions;metadata=[]} in
  let orbits=Grid_symmetry.certified_place_orbits ~check:ignore
    ~deadline:(Unix.gettimeofday()+.2.) net in
  assert(orbits.(1)=[1;3]);
  assert(orbits.(5)=[5]);
  let floors=[|Z.one;Z.one;Z.one;Z.of_int 4;Z.of_int 2;Z.one|] in
  let violation=Bound.{place=1;previous=Z.one;required=Z.of_int 2;certified=false} in
  let next,propagated=Bound.expand_floors ~check:ignore
    ~orbit:(Array.get orbits) floors [violation] in
  assert(propagated=[]);
  assert(next=[|Z.one;Z.of_int 4;Z.one;Z.of_int 4;Z.of_int 2;Z.one|])

let () =
  let names=[|"idle";"waiting";"done";"request";"sent_a";"sent_b";
    "answer_a";"answer_b";"reply";"late";"spare"|] in
  let places=Array.mapi(fun i id->
    Petri.{id;initial=if i=0 || i=10 then Z.one else Z.zero})names in
  let event id pre post=
    let arcs=List.map(fun p->p,Z.one) in
    Petri.Arcs.transition id (arcs pre) (arcs post) in
  let transitions=[|
    event "start" [0] [1;3];
    event "send_a" [3] [4]; event "send_b" [3] [5];
    event "prepare_a" [4] [6]; event "prepare_b" [5] [7];
    event "finish_a" [6] [8]; event "finish_b" [7] [8];
    event "complete" [1;8] [2];
    event "create_late" [2;10] [2;9]; event "deliver_late" [9] [8];
  |] in
  let net=Petri.{places;transitions;metadata=[]} in
  let config=Config.{defaults with auto_strat=true;workers=1;exam="StateSpace"} in
  let reduction=Reduction.analyze net config in
  let packed reduction=Array.exists(fun (g:Reduction.group)->
    g.kind=Reduction.Exclusive && g.places=[|3;4;5;6;7|] && not g.exact)(Reduction.groups reduction) in
  assert(packed reduction);
  let unsafe=event "duplicate" [3;10] [3;4] in
  let unsafe_net={net with transitions=Array.append transitions [|unsafe|]} in
  assert(not(packed (Reduction.analyze unsafe_net config)));
  let module B=Robdds.Table.Make(Symbolic.V) in
  let module S=Symbolic.Make(B) in
  let m=S.Compile.compile net config in
  let reached=S.Explore.explore m in
  let graph=Explicit.explore ~bound:Z.one net in
  assert(Z.equal (Z.of_string(B.count_exact (S.Model.vars m) reached))
    (Z.of_int(Array.length graph.states)));
  Array.iter(fun marking->assert(not(B.equals B.f B.(reached &&& S.Model.marking m marking))))graph.states

let () =
  let count=4 and counter=16 in
  let places=Array.init (counter+1)(fun p->
    Petri.{id="p"^string_of_int p;initial=if p<counter && p mod 4=0 then Z.one else Z.zero}) in
  let transitions=Array.init (2*count)(fun i->
    let p=4*(i/2) in
    if i mod 2=0 then Petri.Arcs.transition ("start"^string_of_int i) [p,Z.one] [p+1,Z.one;p+3,Z.one]
    else Petri.Arcs.transition ("finish"^string_of_int i) [p+1,Z.one;p+3,Z.one] [p+2,Z.one;counter,Z.one]) in
  let net=Petri.{places;transitions;metadata=[]} in
  let initial=Petri.initial net in
  let units=List.init count(fun i->[|4*i;4*i+1;4*i+2|]) in
  let messages=Array.init (counter+1)(fun p->
    if p=counter then Z.zero else
    match p mod 4 with 1->Z.minus_one | 3->Z.one | _->Z.zero) in
  let completed=Array.init (counter+1)(fun p->
    if p=counter then Z.one else if p mod 4=2 then Z.minus_one else Z.zero) in
  let uncovered=Array.init (counter+1)(fun p->p=counter || p mod 4=3) in
  let vectors=Marking_facts.complete_positive ~check:ignore net ~initial
    ~basis:[|completed;messages|] ~positive:[||] ~unit_sums:units ~uncovered in
  assert(Array.length vectors=2);
  let bound p=Array.fold_left(fun best v->
    if Z.sign v.(p)<=0 then best else
    let total=Array.fold_left Z.add Z.zero (Array.map2 Z.mul v initial) in
    Z.min best (Z.div total v.(p))) (Z.of_int 100) vectors in
  assert(Z.equal (bound counter) (Z.of_int count));
  for i=0 to count-1 do assert(Z.equal (bound (4*i+3)) (Z.of_int count)) done;
  let loose=Array.make (counter+1) (Some(Z.of_int 1000)) in
  let tightened=Marking_facts.complete_positive ~limits:loose ~check:ignore net ~initial
    ~basis:[|completed;messages|] ~positive:[||] ~unit_sums:units
    ~uncovered:(Array.make (counter+1) false) in
  assert(Array.exists(fun v->
    Z.sign v.(counter)>0 &&
    Z.equal (Z.div (Array.fold_left Z.add Z.zero (Array.map2 Z.mul v initial)) v.(counter))
      (Z.of_int count))tightened);
  assert(Array.exists(fun v->
    Z.sign v.(3)>0 &&
    Z.equal (Z.div (Array.fold_left Z.add Z.zero (Array.map2 Z.mul v initial)) v.(3))
      (Z.of_int count))tightened);
  let invalid=Array.copy messages in
  invalid.(3)<-Z.of_int 2;
  assert(Marking_facts.complete_positive ~check:ignore net ~initial ~basis:[|invalid|]
    ~positive:[||] ~unit_sums:units ~uncovered=[||]);
  let reduction=Reduction.analyze net Config.{defaults with auto_strat=true;workers=1} in
  let replay id value path=
    let marking=List.fold_left(fun m event->
      let tr=net.transitions.(event) in
      assert(Petri.enabled tr m);
      Petri.fire tr m)initial path in
    let actual=if id="max_token_in_place" then Array.fold_left Z.max Z.zero marking
      else Array.fold_left Z.add Z.zero marking in
    assert(Z.equal actual value) in
  let max_place,max_total=Explicit.state_space_witnesses ~check:ignore ~timeout:2.
    ~on_result:replay net reduction in
  let graph=Explicit.explore ~bound:(Z.of_int count) net in
  let expected_place=Array.fold_left(fun n m->Array.fold_left Z.max n m)Z.zero graph.states in
  let expected_total=Array.fold_left(fun n m->Z.max n (Array.fold_left Z.add Z.zero m))Z.zero graph.states in
  assert(max_place=Some expected_place);
  assert(max_total=Some expected_total);
  let early_metrics=Hashtbl.create 2 and early_bounds=Hashtbl.create (counter+1) in
  Early_proofs.state_space ~check:ignore ~deadline:(Unix.gettimeofday()+.5.) net
    Config.{defaults with auto_strat=true;workers=1}
    ~on_total:ignore ~on_bounds:(List.iter(fun(p,b)->Hashtbl.replace early_bounds p b))
    ~on_witness:replay (Hashtbl.replace early_metrics);
  assert(Hashtbl.find early_metrics "max_token_in_place"=expected_place);
  assert(Hashtbl.find early_metrics "max_token_per_marking"=expected_total);
  assert(Hashtbl.find early_bounds places.(counter).id=expected_place)

let () =
  (* The shared counters require combining the signed message balance
     with many phase invariants. The supplied bounds are certified but
     substantially wider than the structural limits. *)
  let count=160 in
  let message=3*count and finished=3*count+1 in
  let places=Array.init (finished+1)(fun p->
    Petri.{id="p"^string_of_int p;initial=if p<message && p mod 3=0 then Z.one else Z.zero}) in
  let transitions=Array.init (3*count)(fun i->
    let p=3*(i/3) and id="t"^string_of_int i in
    match i mod 3 with
    | 0->Petri.Arcs.transition id [p,Z.one] [p+1,Z.one;message,Z.one]
    | 1->Petri.Arcs.transition id [p+1,Z.one;message,Z.one] [p+2,Z.one;finished,Z.one]
    | _->Petri.Arcs.transition id [p+1,Z.one;message,Z.one] [p,Z.one]) in
  let net=Petri.{places;transitions;metadata=[]} in
  let certified_bounds=Array.to_list(Array.map(fun (p:Petri.place)->p.id,Z.of_int 10000)places) in
  let reduction=Reduction.analyze ~certified_bounds net Config.{defaults with auto_strat=true;workers=2} in
  let bounds=Reduction.bounds reduction in
  assert(Reduction.completed_invariants reduction>0);
  assert(Z.equal bounds.(message) (Z.of_int count));
  assert(Z.equal bounds.(finished) (Z.of_int count));
  assert((Reduction.invariant_bounds reduction).(message));
  assert((Reduction.invariant_bounds reduction).(finished))
