open Lib_mcc
open Mcc_test_common

let symmetry_place id n = {Petri.id;initial=Z.of_int n}
let symmetry_transition id pre post =
  let unit_arcs=List.map(fun p->p,Z.one) in
  Petri.Arcs.transition id (unit_arcs pre) (unit_arcs post)

let philosophers_population ?(packed=false) n =
  let index role p=if packed then 3*p+role else role*n+p in
  let places=Array.init (3*n+1)(fun i->
    if i=3*n then symmetry_place "fork" 1 else
    let role,p=if packed then i mod 3,i/3 else i/n,i mod n in
    let name=[|"think_";"wait_";"eat_"|].(role) in
    symmetry_place (name^string_of_int p) (if role=0 then 1 else 0)) in
  let transitions=Array.init (2*n)(fun t->
    let p=t mod n in
    if t<n then symmetry_transition ("wait"^string_of_int p) [index 0 p] [index 1 p]
    else symmetry_transition ("take"^string_of_int p) [index 1 p;3*n] [index 2 p]) in
  {Petri.places;transitions;metadata=[]}

let dekker_symmetry n =
  let places=Array.init (2*n)(fun i->
    symmetry_place (Printf.sprintf "flag_%d_%d" (i/n) (i mod n)) (if i<n then 1 else 0)) in
  let transitions=Array.init (n*n)(fun t->
    let i=t/n and j=t mod n in
    if i=j then symmetry_transition ("raise"^string_of_int i) [i] [n+i]
    else symmetry_transition (Printf.sprintf "withdraw_%d_%d" i j) [n+i;n+j] [i;n+j]) in
  {Petri.places;transitions;metadata=[]}

let with_symmetry_pnml (net:Petri.t) f =
  let xml=Buffer.create 4096 in
  let add format=Printf.bprintf xml format in
  Array.iter(fun (p:Petri.place)->
    add "<place id='%s'><initialMarking><text>%s</text></initialMarking></place>" p.id (Z.to_string p.initial)
  )net.places;
  Array.iteri(fun i (t:Petri.transition)->
    add "<transition id='%s'/>" t.id;
    let arcs input xs=List.iteri(fun j (p,n)->
      let place=net.places.(p).id in
      let source,target=if input then place,t.id else t.id,place in
      add "<arc id='a%d_%b_%d' source='%s' target='%s'><inscription><text>%s</text></inscription></arc>"
        i input j source target (Z.to_string n))xs in
    arcs true t.pre;arcs false t.post
  )net.transitions;
  temp (wrap(Buffer.contents xml)) f

let case_1 () =
  let net=philosophers_population 4 in
  let detect ?(observed=Array.make 13 false) net=Symmetry.detect ~check:ignore ~observed net in
  let sizes families=List.map(fun f->Array.length f.Symmetry.members)families in
  let families=detect net in
  assert(sizes families=[4]);
  let marked=Array.copy net.places in
  marked.(0)<-{marked.(0) with initial=Z.of_int 2};
  assert(sizes(detect {net with places=marked})=[3]);
  let arcs=Array.copy net.transitions in
  arcs.(4)<-Petri.Arcs.transition "take0" [4,Z.one;12,Z.of_int 2] [8,Z.one];
  assert(sizes(detect {net with transitions=arcs})=[3]);
  let formula=Property.And[Property.Le(Property.Tokens["think_0"],Property.Constant Z.one);
                           Property.Fireable["take1"]] in
  let observed=Property.observed_places ~check:ignore ~generic_formula:formula net "OneSafe" in
  assert(sizes(detect ~observed net)=[2]);
  let asymmetric=Array.mapi(fun i (t:Petri.transition)->
    if i<4 then t else Petri.Arcs.transition t.id [i,Z.one;12,Z.of_int i] t.post)net.transitions in
  assert(detect {net with transitions=asymmetric}=[]);
  let coupled=dekker_symmetry 5 in
  let coupled_families net=Symmetry.detect ~check:ignore ~observed:(Array.make 10 false) net in
  let found=coupled_families coupled in
  assert(sizes found=[5] && List.for_all(fun f->not f.Symmetry.local)found);
  assert(Population.build ~check:ignore coupled found=None);
  let partial={coupled with transitions=Array.of_list(List.filter(fun (t:Petri.transition)->
    t.id<>"withdraw_0_1")(Array.to_list coupled.transitions))} in
  assert(sizes(coupled_families partial)=[3]);
  let cycle={Petri.places=Array.init 5(fun i->symmetry_place ("slot"^string_of_int i) 1);
    transitions=Array.init 5(fun i->symmetry_transition ("step"^string_of_int i) [i] [(i+1) mod 5]);
    metadata=[]} in
  (* Refinement assigns the same color around the cycle, but no process
     transposition preserves its directed arcs. *)
  assert(Symmetry.detect ~check:ignore ~observed:(Array.make 5 false) cycle=[]);
  let config={Config.defaults with auto_strat=true;workers=1;diagnostics=true;exam="ReachabilityDeadlock"} in
  with_symmetry_pnml net (fun path->
    let plain=Solver.run_pt path {config with auto_strat=false} in
    let auto=Solver.run_pt path config in
    let inspect=Solver.inspect_auto_strat path config in
    let open Yojson.Safe.Util in
    List.iter(fun field->assert(member field plain=member field auto))["states";"deadlocks";"verdicts"];
    let report=auto |> member "auto_strategy" |> member "symmetry" in
    assert(member "aggregation_reason" report=`String "within_native_capacity");
    assert(List.length(to_list(member "families" report))=1);
    let graph=Explicit.explore ~bound:Z.one net in
    assert(member "states" auto=`String(string_of_int(Array.length graph.states)));
    let deadlocks=Array.fold_left(fun n edges->if edges=[] then n+1 else n)0 graph.edges in
    assert(member "deadlocks" auto=`String(string_of_int deadlocks));
    assert(strategy_history (member "auto_strategy_history" inspect)=
             strategy_history (member "auto_strategy_history" auto)));
  let packed=philosophers_population ~packed:true 4 in
  let open Yojson.Safe.Util in
  with_symmetry_pnml packed(fun path->
    let result=Solver.run_pt path config in
    let explicit=Explicit.explore ~bound:Z.one packed in
    assert(member "states" result=`String(string_of_int(Array.length explicit.states))));
  let quotient=Option.get(Population.build ~check:ignore net families) in
  let model=S.Compile.compile quotient.net config in
  let reached=S.Explore.explore model in
  let deadlocks=S.Image.deadlocks model reached in
  let module Count=Population.Count(B) in
  let coordinate place n=S.Model.token_value model place (Z.of_int n) in
  let count=Count.create ~check:ignore quotient ~coordinate
    ~count:(fun set->Z.of_string(B.count_exact (S.Model.vars model) set)) in
  let explicit=Explicit.explore ~bound:Z.one net in
  assert(Z.equal (count reached) (Z.of_int(Array.length explicit.states)));
  assert(Z.equal (count deadlocks) (Z.of_int(Array.fold_left(fun n edges->
    if edges=[] then n+1 else n)0 explicit.edges)));
  let events,_=Option.get(S.Witness.witness model ~reached ~target:deadlocks) in
  let events,markings=Population.lift ~check:ignore quotient events in
  let final=List.fold_left(fun marking id->Petri.fire(Petri.transition net id)marking)(Petri.initial net)events in
  assert(final=List.hd(List.rev markings) && Petri.successors net final=[]);
  print_endline "Exact incidence symmetry, partial groups, property observations and population lifting passed"

let independent_population n =
  let places=Array.init (2*n)(fun i->
    symmetry_place ((if i<n then "start" else "done")^string_of_int(i mod n)) (if i<n then 1 else 0)) in
  let transitions=Array.init n(fun i->symmetry_transition ("finish"^string_of_int i) [i] [i+n]) in
  {Petri.places;transitions;metadata=[]}

let case_2 () =
  let first=independent_population 3 and second=independent_population 2 in
  let offset=Array.length first.places in
  let places=Array.append first.places (Array.map(fun (p:Petri.place)->
    {p with id="other_"^p.id})second.places) in
  let transitions=Array.append first.transitions (Array.map(fun (t:Petri.transition)->
    let shift=List.map(fun (p,w)->p+offset,w) in
    Petri.Arcs.transition ("other_"^t.id) (shift t.pre) (shift t.post))second.transitions) in
  let net=Petri.{places;transitions;metadata=[]} in
  let all=Property.Fireable["finish0";"finish1";"finish2"] in
  let specific=Property.Fireable["finish0"] in
  let queries=Property.[{id="all";formula=EF all};{id="none";formula=AF(Neg all)};
    {id="specific";formula=EX specific}] in
  match Population.ctl_plan ~check:ignore net queries with
  | [(full,shared);(partial,[mapped])]->
    assert(Array.length full.net.transitions=2);
    assert(List.map(fun (p:Property.t)->p.id)shared=["all";"none"]);
    assert(Array.length partial.net.transitions=3);
    assert(mapped.id="specific");
    assert(Population.map_properties ~check:ignore full [List.nth queries 2]=None)
  | _->failwith "CTL population quotients should compose, share and preserve individual observations"

let case_3 () =
  let config={Config.defaults with auto_strat=true;workers=1;diagnostics=true} in
  let open Yojson.Safe.Util in
  let describe net config=Auto_strategy.select ~check:ignore net config |> Auto_strategy.describe_selection in
  assert(Config.variable_capacity Config.C68mt=65536);
  List.iter(fun n->assert(Config.backend(Z.of_int n)=Config.C68mt))[255;256;257;65535;65536];
  (try ignore(Config.backend(Z.of_int 65537));assert false
   with Status.Error(Status.Unsupported,_)->());
  (* Keep solver fixtures bounded; test the actual capacity boundary above. *)
  let limit=256 in
  let at=describe (independent_population limit) config |> member "symmetry" in
  assert(member "variables_before" at=`Int limit && member "variables_after" at=`Int limit);
  assert(member "aggregation_reason" at=`String "within_native_capacity");
  let net=independent_population (limit+1) in
  let unsupported=describe net {config with exam="UpperBounds"} |> member "symmetry" in
  assert(member "aggregation_reason" unsupported=`String "within_native_capacity");
  assert(member "variables_before" unsupported=member "variables_after" unsupported);
  with_symmetry_pnml net (fun path->
    List.iter(fun exam->
      let result=Solver.run_pt path {config with exam} in
      let choice=member "auto_strategy" result in
      let report=member "symmetry" choice in
      assert(member "aggregation_reason" report=`String "within_native_capacity");
      assert(to_int(member "variables_before" report)=limit+1);
      assert(to_int(member "variables" result)=limit+1);
      assert(member "implementation" result=`String "c68mt");
      assert(member "states" result=`String(Z.to_string(Z.shift_left Z.one (limit+1))));
      assert(member "deadlocks" result=`String "1");
      if exam="OneSafe" then assert(result |> member "verdicts" |> member "OneSafe" = `Bool true)
    )["StateSpace";"OneSafe"]);
  let limit=5 in
  with_symmetry_pnml (philosophers_population (limit+1)) (fun path->
    let result=Solver.run_pt path {config with exam="ReachabilityDeadlock"} in
    assert(result |> member "verdicts" |> member "deadlock" = `Bool true);
    let expected=Z.mul (Z.of_int(limit+3)) (Z.shift_left Z.one limit) in
    assert(member "states" result=`String(Z.to_string expected));
    assert(member "deadlocks" result=`String(string_of_int(limit+1)));
    let trace=member "trace" result in
    let net=Pnml.parse path in
    let rec check_trace = function
      | [],[last]->assert(Petri.successors net last=[])
      | event::events,source::(target::_ as rest)->
        assert(Petri.fire (Petri.transition net event) source=target);
        check_trace(events,rest)
      | _->assert false in
    let markings=to_list(member "markings" trace) |> List.map(fun m->
      to_list m |> List.map(fun token->Z.of_string(to_string token)) |> Array.of_list) in
    assert(List.hd markings=Petri.initial net);
    check_trace(List.map to_string(to_list(member "transitions" trace)),markings));
  print_endline "16-bit capacity threshold, exact large counts, OneSafe and original deadlock traces passed"

let case_4 () =
  (* Each transition advances a train token one place and a clearance token
     two places backwards, as in the large CircularTrains instance. *)
  let size=6 in
  let next i=(i+1) mod size and previous i=(i+size-1) mod size in
  let tracks=Array.init (2*size)(fun p->
    let i=p mod size in
    if p<size then symmetry_place ("section"^string_of_int i) (if i mod 3=0 then 1 else 0)
    else symmetry_place ("free"^string_of_int i) (if i mod 3=0 then 0 else 1)) in
  let events=Array.init size(fun i->
    symmetry_transition ("move"^string_of_int i) [i;size+next i] [next i;size+previous i]) in
  let net={Petri.places=tracks;transitions=events;metadata=[]} in
  let check=ignore in
  let order=match Marked_graph_liveness.prove ~check net with
    | Some(Marked_graph_liveness.Firing_order order)->order
    | _->assert false in
  assert(List.sort Int.compare order=List.init size Fun.id);
  let final=List.fold_left(fun marking t->Petri.fire events.(t) marking)(Petri.initial net)order in
  assert(final=Petri.initial net);
  (* Leave the rest of the ring marked but starve an entire clearance cycle. *)
  let blocked={net with places=Array.mapi(fun p (place:Petri.place)->
    if p>=size && p mod 2=0 then {place with initial=Z.zero} else place)tracks} in
  let cycle=match Marked_graph_liveness.prove ~check blocked with
    | Some(Marked_graph_liveness.Unmarked_cycle cycle)->cycle
    | _->assert false in
  let producer,consumer=Option.get(Petri.unit_marked_graph ~check blocked) in
  let following=List.tl cycle @ [List.hd cycle] in
  List.iter2(fun p q->
    assert(Z.equal blocked.places.(p).initial Z.zero && consumer.(p)=producer.(q)))cycle following;
  let weighted=Array.copy events in
  weighted.(0)<-Petri.Arcs.transition events.(0).id [0,Z.of_int 2;size+1,Z.one] events.(0).post;
  assert(Marked_graph_liveness.prove ~check {net with transitions=weighted}=None);
  let base={Config.defaults with workers=1;diagnostics=true} in
  let open Yojson.Safe.Util in
  List.iter(fun (net,expected)->
    with_symmetry_pnml net (fun model_path->
      List.iter(fun exam->
        let config={base with exam} in
        let ordinary=Solver.run_pt model_path config in
        let automatic=Solver.run_pt model_path {config with auto_strat=true} in
        let inspection=Solver.inspect_auto_strat model_path config in
        assert(ordinary |> member "verdicts" |> member exam = `Bool expected);
        assert(member "verdicts" ordinary=member "verdicts" automatic);
        assert(member "variables" automatic=`Int 0);
        assert(strategy_history (member "auto_strategy_history" automatic)=
             strategy_history (member "auto_strategy_history" inspection))
      )["Liveness";"QuasiLiveness"]
    )
  )[net,true;blocked,false];
  assert(match Auto_strategy.select ~check ~generic_formula:Property.False net
    {base with auto_strat=true;exam="Liveness"} with
    | Auto_strategy.Marked_graph _->false
    | _->true);
  print_endline "Marked graph liveness certificates agree with symbolic verdicts"

let run () =
  let selected_profile={Config.defaults with auto_strat=false;encoding="binary";
    order="transition-interleaved"} in
  assert(Auto_strategy.bit_order_probe_eligible ~auto_strategy_requested:true ~native:true
    selected_profile ~transition_count:16 ~required_variables:(Z.of_int 70));
  assert(not(Auto_strategy.bit_order_probe_eligible ~auto_strategy_requested:false ~native:true
    selected_profile ~transition_count:16 ~required_variables:(Z.of_int 70)));
  assert(not(Auto_strategy.bit_order_probe_eligible ~auto_strategy_requested:true ~native:false
    selected_profile ~transition_count:16 ~required_variables:(Z.of_int 70)));
  let probe completed_transitions all_transitions_completed budget_exhausted total_native_nodes initial_state_nodes =
    Auto_strategy.{completed_transitions;all_transitions_completed;budget_exhausted;
      total_native_nodes;initial_state_nodes} in
  let choice i c=Auto_strategy.select_bit_order ~interleaved:i ~contiguous:c |> fst in
  assert(choice (probe 3 false true (Some 100) (Some 10))
    (probe 4 false true (Some 200) (Some 20))=Auto_strategy.Transition_contiguous);
  assert(choice (probe 4 false true (Some 100) (Some 10))
    (probe 4 true false (Some 200) (Some 20))=Auto_strategy.Transition_contiguous);
  assert(choice (probe 16 true false (Some 100) (Some 10))
    (probe 16 true false (Some 90) (Some 20))=Auto_strategy.Transition_contiguous);
  assert(choice (probe 16 true false (Some 100) (Some 20))
    (probe 16 true false (Some 100) (Some 10))=Auto_strategy.Transition_contiguous);
  assert(choice (probe 4 false true (Some 10) (Some 1))
    (probe 4 false true (Some 20) (Some 2))=Auto_strategy.Transition_interleaved);
  case_1 ();
  case_2 ();
  case_3 ();
  case_4 ()
