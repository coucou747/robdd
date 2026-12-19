open Lib_mcc
open Mcc_test_common

let case_1 () =
 let net={Petri.places=[|{id="stock";initial=Z.of_int 3};{id="empty";initial=Z.zero}|];
  transitions=[|Petri.transition_of_arrays "drain" [|Z.one;Z.zero|] [|Z.zero;Z.zero|];
                Petri.transition_of_arrays "empty-drain" [|Z.zero;Z.one|] [|Z.zero;Z.zero|]|];metadata=[]} in
 let reduction=Reduction.analyze net Config.defaults in
 assert((Reduction.bounds reduction)=[|Z.of_int 3;Z.zero|]);
 assert((Reduction.certified reduction)=[|true;true|]);
 assert((Reduction.initial_floor reduction)=[|false;false|]);
 let graph=Explicit.explore ~bounds:(Reduction.bounds reduction) ~bound:Z.one net in
 assert(Array.length graph.states=4);
 List.iter(fun encoding->List.iter(fun representation->List.iter(fun strategy->
   let model=S.Compile.compile net {Config.defaults with encoding;representation;strategy;workers=1} in
   let reached=S.Explore.explore model in
   let expected=S.Arithmetic.any(Array.to_list(Array.map(S.Model.marking model)graph.states)) in
   assert(B.equals reached expected);
   assert(B.count_exact (S.Model.vars model) reached="4");
   assert(B.count_exact (S.Model.vars model)(S.Image.deadlocks model reached)="1");
   (match S.Witness.witness model ~reached ~target:(S.Image.deadlocks model reached) with
    | Some(steps,markings)->assert(steps=["drain";"drain";"drain"]);assert(List.hd markings=Petri.initial net)
    | None->assert false)
 ) ["bfs-frontier";"bfs-reached";"chaining";"delta-worklist";"block-closure";"block-delta";"hierarchical-closure"]) ["auto";"relation"]) ["binary";"one-hot"];
 expect_status Bound_exceeded(fun()->S.Compile.compile net {Config.defaults with bounds="uniform";bound=Z.one});
 let explicit_limit=Reduction.analyze net {Config.defaults with bounds="uniform";bound=Z.one} in
 assert((Reduction.bounds explicit_limit)=[|Z.one;Z.zero|]);assert((Reduction.initial_floor explicit_limit)=[|false;false|]);
 let huge=Z.shift_left Z.one 128 in
 let large={net with places=[|{id="stock";initial=huge}|];
   transitions=[|Petri.transition_of_arrays "drain" [|Z.one|] [|Z.zero|]|]} in
 let planned=Reduction.analyze large Config.defaults in
 assert(Z.equal (Reduction.bounds planned).(0)huge);assert((Reduction.certified planned).(0));
 let wide=S.Compile.compile large Config.defaults in
 assert(S.Model.required_variables wide>256);
 assert(B.count_exact (S.Model.vars wide)(S.Model.initial wide)="1");
 print_endline "Monotone bounds preserve initial markings, explicit caps and native capacity"

let case_2 () =
 let z=Z.of_int in
 let places=Array.map(fun (id,tokens)->Petri.{id;initial=z tokens})
   [|"stock",256;"left",0;"right",0;"reserve",5;"weighted",0;"locked",0;"other",0|] in
 let transition id pre post =
   let arcs=List.map(fun (place,weight)->place,z weight) in
   Petri.Arcs.transition id (arcs pre) (arcs post) in
 let transitions=[|
   transition "left" [0,1] [1,1];
   transition "right" [0,1] [2,1];
   transition "weighted" [3,3] [3,1;4,2];
   transition "disabled" [0,1;5,1] [5,1;6,10];
   transition "unlimited" [] [1,1;2,1;4,1;6,1]
 |] in
 let net=Petri.{places;transitions;metadata=[]} in
 let manual=Reduction.analyze net Config.defaults in
 assert(Z.equal (Reduction.bounds manual).(1) Z.one);
 let seeded={Config.defaults with seed_repeated_bounds=Some true} in
 let reduction=Reduction.analyze net seeded in
 List.iter(fun (i,expected)->
   assert(Z.equal (Reduction.bounds reduction).(i) (z expected));
   assert((Reduction.repeated_firing_floor reduction).(i));
   assert(not (Reduction.certified reduction).(i))
 )[1,256;2,256;4,4];
 assert(Z.equal (Reduction.bounds reduction).(6) Z.one);
 assert(not (Reduction.repeated_firing_floor reduction).(6));
 let floors=Array.make (Array.length places) Z.one in
 floors.(1)<-z 512;
 let resumed=Reduction.analyze ~floor_bounds:floors net seeded in
 assert(Z.equal (Reduction.bounds resumed).(1) (z 512));
 assert(Z.equal (Reduction.bounds resumed).(2) (z 256));
 let uniform=Reduction.analyze net {seeded with bounds="uniform";bound=z 8} in
 assert(Z.equal (Reduction.bounds uniform).(1) (z 8));
 assert(Array.for_all not (Reduction.repeated_firing_floor uniform));
 let legacy=Symbolic.prepare_legacy net {seeded with reduction="none"} in
 assert(Z.equal (Symbolic.legacy_bounds legacy).(1) (z 256));
 assert(Z.equal (Symbolic.legacy_bounds legacy).(4) (z 4));
 let config={Config.defaults with auto_strat=true;exam="CTLFireability"} in
 let select ?floor_bounds config net =
   match Auto_strategy.select ~check:ignore ?floor_bounds net config with
   | Auto_strategy.Symbolic_plan(profile,Symbolic.Reduced(reduction,_,_),_)->
     profile.seed_repeated_bounds,(Reduction.bounds reduction)
   | _->assert false in
 assert(select config net=(Some true,(Reduction.bounds reduction)));
 assert(select {config with seed_repeated_bounds=Some false} net=(Some false,(Reduction.bounds manual)));
 assert(fst(select config {net with transitions=[|transitions.(4)|]})=Some false);
 assert(fst(select ~floor_bounds:(Reduction.bounds resumed) config net)=Some false);
 assert(fst(select {config with bounds="uniform";bound=z 256} net)=Some false)

let case_3 () =
 let z=Z.of_int in
 let transition id pre post=Petri.transition_of_arrays id [|z pre|] [|z post|] in
 let net={Petri.places=[|{id="stock";initial=z 7}|];
   transitions=[|transition "drain" 4 1;transition "read" 2 2|];metadata=[]} in
 compare net (z 7);
 let model=S.Compile.compile net {Config.defaults with workers=1} in
 let reduction=Option.get (S.Model.reduction model) in
 assert((Reduction.bounds reduction).(0)=z 7 && (Reduction.certified reduction).(0));
 assert((Reduction.counters reduction).(0).step=z 3 && (Reduction.counters reduction).(0).residue=Z.one);
 assert(List.length (S.Model.vars model)=2);
 assert(B.count_exact (S.Model.vars model) (S.Model.domain model)="3");
 assert(B.equals (S.Model.marking model [|z 2|]) B.f);
 let grow={net with places=[|{id="stock";initial=Z.one}|];transitions=[|transition "grow" 0 6|]} in
 let model=S.Compile.compile grow {Config.defaults with bound=z 8;bounds="uniform";workers=1} in
 let successor=S.Image.post model (S.Model.initial model) in
 assert(B.equals successor (S.Model.marking model [|z 7|]));
 let exception Witness of Bound.witness in
 (try S.Explore.check_overflow ~on_bound_exceeded:(fun witness->raise(Witness witness)) model successor;
      assert false
  with Witness witness->
    match witness.violations with
    | [{place=0;previous;required;certified=false}]->assert(previous=z 8 && required=z 13)
    | _->assert false);
 print_endline "Counter strides preserve original markings, guards, properties and overflow witnesses"

let case_4 () =
 (* Check every encoded marking, including unreachable ones. The weighted
    event connects the third place structurally but cannot fire from total 2. *)
 let net={Petri.places=[|{id="p";initial=Z.of_int 2};{id="q";initial=Z.zero};{id="r";initial=Z.zero}|];
   transitions=[|Petri.transition_of_arrays "move" [|Z.one;Z.zero;Z.zero|] [|Z.zero;Z.one;Z.zero|];
                 Petri.transition_of_arrays "weighted" [|Z.zero;Z.of_int 3;Z.zero|] [|Z.zero;Z.of_int 2;Z.one|]|];metadata=[]} in
 List.iter(fun (encoding,order)->List.iter(fun relation->
   let model=S.Compile.compile net {Config.defaults with encoding;order;relation;representation="relation";workers=1} in
   let markings=ref [] in
   B.iter(fun bindings->markings:=S.Model.decode model(fun v->List.assoc v bindings)::!markings)(S.Model.vars model) (S.Model.domain model);
   assert(List.length !markings=6);
   List.iter(fun marking->
     let source=S.Model.marking model marking in
     Array.iter(fun(event:S.event)->let transition=Petri.transition net (S.Model.event_id event) in
       let expected=if Petri.enabled transition marking then S.Model.marking model(Petri.fire transition marking) else B.f in
       assert(B.equals(S.Image.image model event source)expected);
       List.iter(fun target->
         let actual=not(B.equals B.f(B.(&&&)source(S.Image.preimage model event(S.Model.marking model target)))) in
         assert(actual=(Petri.enabled transition marking && Petri.fire transition marking=target))
       )!markings
     )(S.Model.events model)
   )!markings
 ) ["local";"partitioned";"global"]) ["binary","transition-interleaved";"one-hot","transition-interleaved";"binary","bit-interleaved"];
 print_endline "Conserved pivots: exact images and preimages on all valid, including unreachable, markings"

let case_5 () =
 let z=Z.of_int in
 let net={Petri.places=[|{id="p";initial=Z.zero};{id="q";initial=z 6}|];
   transitions=[|Petri.transition_of_arrays "step" [|Z.zero;z 6|] [|z 2;z 3|]|];metadata=[]} in
 compare net (z 6);
 let expected=[|[|Z.zero;z 6|];[|z 2;z 3|];[|z 4;Z.zero|]|] in
 List.iter(fun encoding->List.iter(fun relation->List.iter(fun representation->
   let model=S.Compile.compile net {Config.defaults with encoding;relation;representation;workers=1} in
   let valid=S.Arithmetic.any(Array.to_list(Array.map(S.Model.marking model)expected)) in
   assert(B.equals (S.Model.domain model) valid);
   assert(B.count_exact (S.Model.vars model) valid="3");
   assert(B.count_exact (S.Model.vars model)(S.Explore.explore model)="2");
   assert(B.equals B.f(S.Model.marking model [|Z.one;z 4|]));
   Array.iter(fun marking->
     let source=S.Model.marking model marking in
     let successors=Petri.successors net marking |> List.map(fun (_,next)->S.Model.marking model next) |> S.Arithmetic.any in
     let predecessors=Array.to_list expected |> List.filter_map(fun previous->
       if List.exists(fun (_,next)->next=marking)(Petri.successors net previous)
       then Some(S.Model.marking model previous) else None) |> S.Arithmetic.any in
     assert(B.equals successors (S.Image.post model source));
     assert(B.equals predecessors (S.Image.pre model source));
     assert(B.equals (if Petri.successors net marking=[] then source else B.f) (S.Image.deadlocks model source));
     let formula=Property.Le(Property.Tokens["p"],Property.Constant (z 2)) in
     assert(B.equals (if Property.atom net marking formula then source else B.f)
       (P.evaluate ~check:(fun()->()) model source formula))
   )expected
 )["auto";"relation"])["local";"partitioned";"global"])["binary";"one-hot"];
 let large=Z.shift_left Z.one 80 in
 let large_net={net with places=[|{id="p";initial=large};{id="q";initial=Z.zero}|];
   transitions=[|Petri.transition_of_arrays "step" [|large;Z.zero|] [|Z.zero;z 3|]|]} in
 compare large_net large;
 let model=S.Compile.compile large_net {Config.defaults with workers=1} in
 assert(B.count_exact (S.Model.vars model) (S.Model.domain model)="2");
 assert((S.Model.required_variables model)<=4);
 print_endline "Rational reconstructions enforce divisibility and preserve large exact coefficients"

let case_6 () =
 let z=Z.of_int in
 let transition id pre post=Petri.transition_of_arrays id (Array.map z pre) (Array.map z post) in
 let net={Petri.places=[|{id="p";initial=z 6};{id="q";initial=Z.zero};{id="r";initial=Z.zero}|];
   transitions=[|transition "two" [|2;0;0|] [|0;1;0|];
                 transition "three" [|3;0;0|] [|0;0;1|];
                 transition "read" [|2;0;0|] [|2;0;0|]|];metadata=[]} in
 compare net (z 6);
 List.iter(fun encoding->
   let model=S.Compile.compile net {Config.defaults with encoding;workers=1} in
   assert(List.mem_assoc 0 (Reduction.equations (Option.get (S.Model.reduction model))));
   let reached=S.Explore.explore model in
   assert(not(S.Model.token_bits_cached model 0));
   let formula=Property.Le(Property.Tokens["p"],Property.Constant (z 2)) in
   let expected=Explicit.explore ~bound:(z 6) net in
   let count=Array.fold_left(fun count marking->
     if Property.atom net marking formula then count+1 else count)0 expected.states in
   let actual=P.evaluate ~check:(fun()->()) model reached formula in
   assert(B.count_exact (S.Model.vars model) actual=string_of_int count);
   assert(S.Model.token_bits_cached model 0)
 )["binary";"one-hot"];
 print_endline "Affine guards match the explicit explorer and defer reconstruction until token queries"

let case_7 () =
 (* A conserved total does not authorize exceeding a smaller explicit place
    limit. In particular the eliminated pivot may overflow on an enabled fire. *)
 let net={Petri.places=[|{id="pivot";initial=Z.one};{id="source";initial=Z.one};{id="other";initial=Z.zero}|];
  transitions=[|Petri.transition_of_arrays "into-pivot" [|Z.zero;Z.one;Z.zero|] [|Z.one;Z.zero;Z.zero|];
                Petri.transition_of_arrays "weighted" [|Z.zero;Z.of_int 3;Z.zero|] [|Z.zero;Z.zero;Z.of_int 3|];
                Petri.transition_of_arrays "weighted-pivot" [|Z.of_int 3;Z.zero;Z.zero|] [|Z.zero;Z.zero;Z.of_int 3|];
                Petri.transition_of_arrays "read-other" [|Z.zero;Z.zero;Z.one|] [|Z.zero;Z.zero;Z.one|]|];metadata=[]} in
 List.iter(fun encoding->List.iter(fun relation->
  let model=S.Compile.compile net {Config.defaults with bounds="uniform";bound=Z.one;encoding;relation;workers=1} in
  assert(List.mem_assoc 0 (Reduction.equations (Option.get (S.Model.reduction model))));
  expect_status Bound_exceeded(fun()->S.Explore.explore model)
 ) ["local";"partitioned";"global"]) ["binary";"one-hot"];
 print_endline "Conserved pivot overflow is still rejected under a smaller explicit bound"

let case_8 () =
 let body="<place id='p'/><place id='c'><initialMarking><text>1</text></initialMarking></place>\
 <transition id='grow'/><arc id='a1' source='c' target='grow'/>\
 <arc id='a2' source='grow' target='p'><inscription><text>2</text></inscription></arc>" in
 temp (wrap body)(fun path->
   let pnml_path=path in
   let config={Config.defaults with workers=1;timeout=10.} in
   let result=Solver.run_pt pnml_path config in
   let open Yojson.Safe.Util in
   let states=member "states" result |> to_string in
   let history=member "bound_history" result |> to_list in
   let graph=Explicit.explore ~bound:(Z.of_int 2)(Pnml.parse pnml_path) in
   assert(states=string_of_int(Array.length graph.states));
   assert(states="2");assert(history=[]);
   let bounds=member "reduction" result |> member "bounds" |> to_list in
   let p_bound=List.find(fun b->member "place" b |> to_string="p")bounds in
   assert(member "bound" p_bound |> to_string="2");
   assert(member "certificate" p_bound |> to_bool);
   let explicit=Solver.run_pt pnml_path {config with strategy="explicit"} in
   assert(member "states" explicit |> to_string="2");
   expect_status Bound_exceeded(fun()->Solver.run_pt pnml_path {config with bounds="uniform";bound=Z.one}));
 print_endline "Verified weighted P-invariants establish exact bounds without retry and preserve state counts"

let case_9 () =
 let huge=Z.shift_left Z.one 80 |> Z.to_string in
 let body="<place id='fixed'><initialMarking><text>"^huge^"</text></initialMarking></place>\
 <place id='p'><initialMarking><text>1</text></initialMarking></place><place id='q'/>\
 <transition id='go'/><transition id='back'/>\
 <arc id='a' source='p' target='go'/><arc id='b' source='go' target='q'/>\
 <arc id='c' source='q' target='back'/><arc id='d' source='back' target='p'/>" in
 temp (wrap body)(fun pnml_path->
   let open Yojson.Safe.Util in
   let config={Config.defaults with exam="QuasiLiveness";workers=1;timeout=10.} in
   let run ?properties config=Solver.run_pt ?properties pnml_path config in
   let early=run config and complete=run {config with diagnostics=true} in
   assert(member "verdicts" early=member "verdicts" complete);
   assert(member "verdicts" early |> member "QuasiLiveness" |> to_bool);
   assert(not(member "reachability_complete" early |> to_bool));
   assert(member "states" early=`Null);
   assert(member "reachability_complete" complete |> to_bool);
   assert(member "states" complete=`String "2");
   let property id formula="<property><id>"^id^"</id><formula>"^formula^"</formula></property>" in
   let fireable id="<is-fireable><transition>"^id^"</transition></is-fireable>" in
   let exists goal="<exists-path><finally>"^goal^"</finally></exists-path>" in
   let always condition="<all-paths><globally>"^condition^"</globally></all-paths>" in
   let witnessed=property "exists-back" (exists(fireable "back")) ^
     property "always-back" (always(fireable "back")) in
   let config={config with exam="ReachabilityFireability"} in
   let verify xml unreachable_expected=
     temp ("<property-set>"^xml^"</property-set>")(fun properties->
       let checked=run ~properties config in
       let verdicts=member "verdicts" checked in
       (* The certified backward COI can settle every property without
          constructing the complete forward reachable set. *)
       assert(member "reachability_complete" checked=`Bool false);
       assert(member "states" checked=`Null);
       assert(member "exists-back" verdicts=`Bool true);
       assert(member "always-back" verdicts=`Bool false);
       Option.iter(fun expected->assert(member "unreachable" verdicts=`Bool expected))unreachable_expected) in
   verify witnessed None;
   verify (witnessed ^ property "unreachable" (exists "<false/>")) (Some false))

let case_10 () =
 let huge=Z.shift_left Z.one 128 |> Z.to_string in
 (* An inert self-loop keeps this fixture cyclic so it still exercises
    widening after the acyclic bound pass. *)
 let body="<place id='p'/><place id='start'><initialMarking><text>1</text></initialMarking></place>\
 <transition id='fill'/><arc id='a' source='fill' target='p'><inscription><text>"^huge^"</text></inscription></arc>\
 <transition id='small'/><arc id='b' source='small' target='p'/>\
 <arc id='c' source='start' target='fill'/><arc id='d' source='start' target='small'/>\
 <transition id='stutter'/><arc id='loop-in' source='p' target='stutter'/>\
 <arc id='loop-out' source='stutter' target='p'/>" in
 temp (wrap body)(fun model_path->
   let result=Solver.run_pt model_path {Config.defaults with workers=1;timeout=5.} in
   let automatic=Solver.run_pt model_path {Config.defaults with auto_strat=true;workers=1;timeout=5.} in
   let open Yojson.Safe.Util in
   assert(member "implementation" result=`String "c68mt");
   assert(member "states" result=`String "3");
   List.iter(fun metric->assert(member metric automatic=member metric result))
     ["states";"transitions";"max_token_per_marking";"max_token_in_place"];
   let bound_history=member "bound_history" automatic |> to_list in
   let selection=Solver.inspect_auto_strat ~bound_history model_path
     {Config.defaults with workers=1;timeout=5.} in
   let choices value=member "auto_strategy_history" value |> to_list
     |>List.map(fun choice->member "reason" choice,member "options" choice) in
   assert(choices selection=choices automatic);
   match member "bound_history" result with
   | `List (retry::_)->assert(to_int(member "variables" retry)<=256)
   | _->assert false);
 print_endline "Adaptive bounds preserve C68MT when a retry crosses 256 variables"


let run () =
  case_1 ();
  case_2 ();
  case_3 ();
  case_4 ();
  case_5 ();
  case_6 ();
  case_7 ();
  case_8 ();
  case_9 ();
  case_10 ()
