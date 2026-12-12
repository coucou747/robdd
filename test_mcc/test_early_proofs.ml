open Lib_mcc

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
  let compile constraints=S.compile_prepared ~check ~constraints ~backend:Config.Table plan net config in
  let before=compile [] and after=compile constraints in
  let diagnostics=S.constraint_diagnostics after in
  let count model states=B.count_exact (S.vars model) states in
  assert(List.assoc "domain_factors" diagnostics=`Int 1);
  assert(List.assoc "disabled_events" diagnostics=`Int 1);
  assert(count before (S.domain before)="4");
  assert(count after (S.domain after)="3");
  let states_before=S.explore ~check before and states_after=S.explore ~check after in
  assert(count before states_before="3" && B.equals states_before states_after);
  let implication=Or[Neg(Le(Constant Z.one,Tokens["q"]));Le(Constant Z.one,Tokens["p"])] in
  let implied=compile [Option.get(Property.marking_constraint ~check net implication)] in
  assert(B.equals (S.domain implied) (S.domain after));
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
  let model=S.compile_prepared ~backend:Config.Table ~defer_event_relations:true plan net config in
  let event=(S.events model).(0) in
  assert(not(Lazy.is_val(S.event_relation event)));
  assert(B.equals B.f (S.image model event B.f));
  assert(B.equals B.f (S.preimage model event B.f));
  assert(not(Lazy.is_val(S.event_relation event)));
  assert(not(B.equals B.f (S.image model event (S.initial model))));
  assert(Lazy.is_val(S.event_relation event))
