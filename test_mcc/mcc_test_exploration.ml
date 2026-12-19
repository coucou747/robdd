open Lib_mcc
open Mcc_test_common

let case_1 () =
 (* Generic direct assignments and disjoint cases, across compact leaf levels. *)
 let vars=[5;6;7] in
 let cube number=S.Arithmetic.all(List.mapi(fun bit var->B.assertvar var (number land (1 lsl bit)<>0))vars) in
 let q=6 and r=7 in
 let copy={S.condition=B.t;overwritten=[q];assigned=B.equal_var q r} in
 let cases=[|{S.condition=B.assertfalse q;overwritten=[q];assigned=B.asserttrue q};
             {S.condition=B.asserttrue q;overwritten=[q];assigned=B.assertfalse q}|] in
 for number=0 to 7 do
   let copied=(number land (lnot 2)) lor (if number land 4<>0 then 2 else 0) in
   assert(B.equals(S.Image.post_simple(cube number)copy)(cube copied));
   assert(B.equals(S.Arithmetic.any(Array.to_list(Array.map(S.Image.post_simple(cube number))cases)))(cube(number lxor 2)));
   for target=0 to 7 do
     let belongs=not(B.equals B.f(B.(&&&)(cube number)(S.Image.pre_simple(cube target)copy))) in
     assert(belongs=(target=copied))
   done
 done;
 (* Independent events must all see every delta; queue merging never discards work. *)
 let place i initial=({Petri.id="x"^string_of_int i;initial=Z.of_int initial}:Petri.place) in
 let pair_count=200 in
 let independent count=
   let n=2*count in
   let places=Array.init n(fun i->place i (if i mod 2=0 then 1 else 0)) in
   let transitions=Array.init n(fun i->let pre=Array.make n Z.zero and post=Array.make n Z.zero in
     pre.(i)<-Z.one;post.(if i mod 2=0 then i+1 else i-1)<-Z.one;
     Petri.transition_of_arrays ("flip"^string_of_int i) pre post) in
   {Petri.places;transitions;metadata=[]} in
 let small=independent 3 in
 List.iter(fun strategy->List.iter(fun event_order->List.iter(fun event_groups->
   let model=S.Compile.compile small {Config.defaults with strategy;event_order;event_groups;batch_limit=1;group=2;workers=1} in
   let reached=S.Explore.explore model in
   assert(B.count_exact (S.Model.vars model) reached="8");
   assert((S.Diagnostics.queue_peak model)<=1);
   if strategy="delta-worklist" then assert((S.Diagnostics.merges model)>0)
 ) ["size";"support";"component";"overlap"]) ["pnml";"reverse";"top";"support"])
 ["bfs-frontier";"bfs-reached";"chaining";"delta-worklist";"block-closure";"block-delta";"hierarchical-closure"];
 let interleaved={small with Petri.transitions=
   Array.map(fun i->small.transitions.(i))[|0;2;4;1;3;5|]} in
 let filtered=S.Compile.compile interleaved
   {Config.defaults with representation="relation";group=2;workers=1} in
 assert(S.Model.filters_frontier filtered);
 assert(Array.for_all(fun (event:S.event)->not(Symbolic.Deferred.is_val (S.Model.event_relation event)))(S.Model.events filtered));
 let initial=Petri.initial interleaved in
 let on_frontier _ frontier =
   if (S.Diagnostics.rounds filtered)=2 then begin
     assert((S.Diagnostics.images filtered)=3 && (S.Diagnostics.skipped_images filtered)=3);
     assert(Array.for_all(fun (event:S.event)->
       Symbolic.Deferred.is_val (S.Model.event_relation event)=Petri.enabled (Petri.transition interleaved (S.Model.event_id event)) initial)
       (S.Model.events filtered));
     let expected=Petri.successors interleaved initial
       |> List.map(fun (_,marking)->S.Model.marking filtered marking) |> S.Arithmetic.any in
     assert(B.equals frontier expected)
   end in
 let reached=S.Explore.explore ~on_frontier filtered in
 let oracle=Explicit.explore ~bound:Z.one interleaved in
 assert(B.equals reached (S.Arithmetic.any(Array.to_list(Array.map(S.Model.marking filtered)oracle.states))));
 let model=S.Compile.compile interleaved
   {Config.defaults with strategy="block-closure";event_groups="overlap";group=2;workers=1} in
 let ids groups=Array.to_list(Array.map(fun events->
   Array.to_list(Array.map(fun (event:S.event)->(S.Model.event_id event))events))groups) in
 assert(ids (S.Model.event_groups model)=[["flip0";"flip1"];["flip2";"flip3"];["flip4";"flip5"]]);
 assert(B.count_exact (S.Model.vars model)(S.Explore.explore model)="8");
 let events=Array.mapi(fun i (event:S.event)->
   let reads,writes=match i with
     | 0->[],[0] | 1->[1],[2] | 2->[0],[1] | _->[],[3] in
   S.Model.with_event_supports event ~read_support:reads ~write_set:writes)(Array.sub (S.Model.events model) 0 4) in
 assert(ids(S.Explore.overlap_groups ~check:ignore ~variables:4 ~limit:3 events)=
   [["flip0";"flip4";"flip2"];["flip1"]]);
 let large=independent pair_count in
 let model=S.Compile.compile large {Config.defaults with strategy="chaining";workers=1} in
 assert((S.Model.required_variables model)=pair_count);
 assert(Array.for_all(fun(e:S.event)->match S.Model.event_update e with S.Simple _->true|_->false)(S.Model.events model));
 assert(B.count_exact (S.Model.vars model)(S.Explore.explore model)=Z.to_string(Z.shift_left Z.one pair_count));
 let relational=S.Compile.compile large {Config.defaults with representation="relation";workers=1} in
 assert(S.Model.required_variables relational>256);
 let pre=[|Z.zero|] and post=[|Z.one|] in
 let unbounded={Petri.places=[|place 0 0|];transitions=[|Petri.transition_of_arrays "grow" pre post|];metadata=[]} in
 List.iter(fun strategy->let model=S.Compile.compile unbounded {Config.defaults with strategy;workers=1} in
   expect_status Bound_exceeded(fun()->S.Explore.explore model))
 ["bfs-frontier";"bfs-reached";"chaining";"delta-worklist";"block-closure";"block-delta";"hierarchical-closure"];
 print_endline "Direct updates, cases, event orders/groups, bounded delta queue and 200 state variables passed"

let case_2 () =
 let place id initial : Petri.place={id;initial=Z.of_int initial} in
 let tr id pre post=Petri.transition_of_arrays id (Array.map Z.of_int pre) (Array.map Z.of_int post) in
 let net={Petri.places=[|place "ready" 1;place "done" 0;place "p" 1;place "q" 1|];
   transitions=[|tr "via-p" [|1;0;1;0|] [|0;1;1;0|];
                  tr "via-q" [|1;0;0;1|] [|0;1;0;1|];
                  tr "reset" [|0;1;0;0|] [|1;0;0;0|];
                  tr "drop-p" [|0;0;1;0|] [|0;0;0;0|];
                  tr "drop-q" [|0;0;0;1|] [|0;0;0;0|]|];metadata=[]} in
 let graph=Explicit.explore ~bound:Z.one net in
 List.iter(fun strategy->
   let model=S.Compile.compile net {Config.defaults with strategy;workers=1} in
   assert(Array.length (S.Model.events model)=5);
   assert(Array.length (S.Model.explore_events model)=5);
   assert(Array.length (S.Model.image_events model)=4);
   assert(Array.exists(fun (e:S.event)->S.Model.event_id e="reset")(S.Model.image_events model));
   let exact=S.Arithmetic.any(Array.to_list(Array.map(S.Model.marking model)graph.states)) in
   let reached=S.Explore.explore model in
   assert(B.equals reached exact);
   let after_drop_p=S.Model.marking model (Petri.fire (Petri.transition net "drop-p") (Petri.initial net)) in
   assert(B.equals B.f (P.evaluate ~check:ignore model after_drop_p (Property.Fireable["via-p"])));
   assert(B.equals after_drop_p (P.evaluate ~check:ignore model after_drop_p (Property.Fireable["via-q"])));
   let original=S.Arithmetic.any(Array.to_list(Array.map(fun e->S.Image.image model e after_drop_p)(S.Model.events model))) in
   assert(B.equals original (S.Image.post model after_drop_p))
 )["bfs-frontier";"bfs-reached";"chaining";"delta-worklist";"block-closure";"block-delta";"hierarchical-closure"];
 print_endline "Fused assignments preserve original fireability and exact forward images"

let case_3 () =
 let units=8 in
 let places=Array.init (2*units)(fun i->
   {Petri.id="p"^string_of_int i;initial=if i mod 2=0 then Z.one else Z.zero}) in
 let move id source target=Petri.Arcs.transition id [source,Z.one] [target,Z.one] in
 let transitions=Array.init (3*units)(fun i->
   let a=2*(i/3) and id="t"^string_of_int i in
   match i mod 3 with 0->move id a (a+1) | 1->move id (a+1) a | _->move id a a) in
 let net={Petri.places;transitions;metadata=[]} in
 let config={Config.defaults with auto_strat=true;workers=1;exam="UpperBounds"} in
 let profile,plan,reason=Auto_strategy.prepare ~check:ignore net config in
 assert(reason="independent_components" && profile.strategy="block-closure");
 assert(profile.event_groups="component" && profile.group=3);
 let model=S.Compile.compile_prepared ~backend:Config.C68mt plan net profile in
 assert(Array.length (S.Model.event_groups model)=units);
 let reached=S.Explore.explore model in
 assert(B.count_exact (S.Model.vars model) reached="256");
 assert(P.upper_bounds ~check:ignore model reached ["same",["p0";"p1"];"different",["p0";"p2"]]
   =["same",Z.one;"different",Z.of_int 2]);
 let reads=List.init units(fun i->2*i,Z.one) in
 let joint=Petri.Arcs.transition "joint-move" reads (List.init units(fun i->2*i+1,Z.one)) in
 let net={net with transitions=Array.append transitions [|joint|]} in
 let profile,_,reason=Auto_strategy.prepare ~check:ignore net config in
 assert(reason<>"independent_components" && profile.strategy="bfs-frontier");
 print_endline "Automatic component closure preserves independent blocks and checks cross-component reads"

let case_4 () =
 let producers n=
   let places=Array.init n(fun i->{Petri.id="p"^string_of_int i;initial=Z.zero}) in
   let producer id changed =
     Petri.Arcs.transition id [] (List.map(fun i->i,Z.one)changed) in
   let transitions=Array.init (n+1)(fun i->
     if i=n then producer "both" [0;n-1] else producer ("grow"^string_of_int i) [i]) in
   {Petri.places;transitions;metadata=[]} in
 let config={Config.defaults with bounds="uniform";bound=Z.of_int 3;workers=1} in
 let at_limit=producers 64 in
 let layout=Layout.make at_limit config (Reduction.analyze at_limit config) in
 assert(layout.required=Z.of_int 256 && not layout.shared_temporaries);
 assert(S.Model.required_variables (S.Compile.compile at_limit config)=256);
 let net=producers 80 in
 let layout=Layout.make net config (Reduction.analyze net config) in
 assert(not layout.shared_temporaries && layout.required=Z.of_int 320);
 List.iter(fun config->assert(S.Model.required_variables(S.Compile.compile net config)>256))
   [{config with representation="relation"};{config with relation="partitioned"}];
 let config={config with temporaries="shared"} in
 let layout=Layout.make net config (Reduction.analyze net config) in
 assert(layout.shared_temporaries);
 List.iter(fun order->
   let model=S.Compile.compile net {config with order} in
   assert(List.length (S.Model.vars model)=160);
   assert((S.Model.required_variables model)=164);
   if order="bit-interleaved" then assert(S.Model.current_bits (S.Model.fields model).(0)=[|0;80|]);
   let initial=S.Model.initial model in
   Array.iteri(fun i event->
     let target=Petri.fire net.transitions.(i) (Petri.initial net) in
     let encoded=S.Model.marking model target in
     assert(B.equals encoded (S.Image.image model event initial));
     assert(B.equals initial (S.Image.preimage model event encoded))
   )(S.Model.events model);
   assert(B.count_exact (S.Model.vars model)(S.Image.post model initial)="81")
 )["transition-interleaved";"bit-interleaved"];
 print_endline "Local relations reuse scratch bits and preserve images and preimages across events"

let case_5 () =
 let places=Array.map(fun (id,n)->{Petri.id;initial=Z.of_int n})
     [|"idle",1;"busy",0;"stock",3;"used",0|] in
 let make_transition name pre post =
   let unit_arcs=List.map(fun p->p,Z.one) in
   Petri.Arcs.transition name (unit_arcs pre) (unit_arcs post) in
 let transitions=[|make_transition "work" [0;2] [1;3];make_transition "return" [1] [0]|] in
 let net=Petri.{places;transitions;metadata=[]} in
 let graph=Explicit.explore ~bound:(Z.of_int 3) net in
 List.iter(fun order->
     let config={Config.defaults with order;temporaries="shared";workers=1} in
     let model=S.Compile.compile net config in
     assert((match S.Model.event_update (S.Model.events model).(0) with S.Mixed _->true | _->false));
     let markings=Array.map(S.Model.marking model)graph.states in
     let reached=S.Arithmetic.any(Array.to_list markings) in
     assert(B.equals reached (S.Explore.explore model));
     Array.iteri(fun i marking->
         let successors=List.map(fun (_,j)->markings.(j))graph.edges.(i) |> S.Arithmetic.any in
         let predecessors=Array.to_list(Array.mapi(fun j edges->
             if List.exists(fun (_,k)->k=i)edges then markings.(j) else B.f)graph.edges)
             |> S.Arithmetic.any in
         assert(B.equals successors (S.Image.post model marking));
         assert(B.equals predecessors (S.Image.pre ~source:reached model marking)))markings)
   ["transition-interleaved";"bit-interleaved"];
 print_endline "Mixed local updates preserve constant targets, forward images and guarded preimages"

let case_6 () =
 let places=Array.map(fun (id,n)->{Petri.id;initial=Z.of_int n})
     [|"idle",1;"ready",0;"counter",1|] in
 let transitions=[|
   Petri.Arcs.transition "enter" [0,Z.one] [1,Z.one];
   Petri.Arcs.transition "grow" [1,Z.one] [2,Z.one]
 |] in
 let net=Petri.{places;transitions;metadata=[]} in
 List.iter(fun strategy->List.iter(fun reduction->
     let config={Config.defaults with strategy;reduction;exam="ReachabilityDeadlock";bounds="uniform";workers=1} in
     let too_small=S.Compile.compile net config in
     (* Entering ready changes the guard of grow, while the full counter is
        untouched until grow itself fires. *)
     let exception Overflow of Bound.witness in
     (try
        ignore(S.Explore.explore ~on_bound_exceeded:(fun witness->raise(Overflow witness)) too_small);
        failwith "overflow check missed a newly enabled transition"
      with Overflow witness->
        assert(witness.transition="grow");
        assert((List.map(fun (v:Bound.violation)->v.place,v.required)witness.violations)
               =[2,Z.of_int 2]));
     let bound=Z.of_int 2 in
     let graph=Explicit.explore ~bound net in
     let model=S.Compile.compile net {config with bound} in
     let expected=S.Arithmetic.any(Array.to_list(Array.map(S.Model.marking model)graph.states)) in
     assert(B.equals expected (S.Explore.explore model)))["none";"structural"])
   ["chaining";"bfs-frontier"];
 print_endline "Local exploration checks successor overflow when a newly enabled guard changes"


let run () =
  case_1 ();
  case_2 ();
  case_3 ();
  case_4 ();
  case_5 ();
  case_6 ()
