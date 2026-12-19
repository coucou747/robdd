open Lib_mcc
open Mcc_test_common

let test_loop_shortcuts padding =
  let reservoir=32768 in
  let base=[|"a",1;"b",0;"exit",0;"fuel",32;"used",0;"gate",1|] in
  let places=Array.append base (Array.init padding (fun i -> "reserve" ^ string_of_int i,reservoir))
    |> Array.map (fun (id,n) -> {Petri.id;initial=Z.of_int n}) in
  let transition id pre post =
    let arcs weights=List.map (fun (i,weight) -> i,Z.of_int weight) weights in
    Petri.Arcs.transition id (arcs pre) (arcs post) in
  (* The return transition reads a reserve that only an unrelated transition
     can change. Its guard must survive composition through the shared slot. *)
  let reserve_start=Array.length base in
  let guard=if padding=0 then [] else [reserve_start,reservoir] in
  let transitions=Array.append [|
    transition "step" [0,1;3,1] [1,1;4,1];
    transition "back" ((1,1)::guard) ((0,1)::guard);
    transition "stop" [1,1] [2,1]
  |] (Array.init padding (fun i ->
    transition ("spend" ^ string_of_int i) [5,1;reserve_start+i,1] [])) in
  let net=Petri.{places;transitions;metadata=[]} in
  let explicit=Explicit.explore ~bound:(Z.of_int reservoir) net in
  List.iter (fun (relation,temporaries,order) ->
      let config={Config.defaults with workers=1;relation;temporaries;order;event_order="reverse"} in
      let model=S.Compile.compile net config in
      let expected=S.Arithmetic.any (Array.to_list (Array.map (S.Model.marking model) explicit.states)) in
      let on_states states=assert(B.(equals f (states &&& not' expected))) in
      let reached=S.Explore.explore ~on_states ~and_exists_bounded:B.and_exists_bounded model in
      let deadlocks=S.Arithmetic.any (Array.to_list (Array.mapi (fun i edges ->
          if edges=[] then S.Model.marking model explicit.states.(i) else B.f) explicit.edges)) in
      assert(B.equals reached expected);
      assert(B.equals (S.Image.deadlocks model reached) deadlocks);
      assert((S.Diagnostics.shortcut_images model)>0);
      let shortcut=List.find (fun (shortcut : S.loop_shortcut) ->
          shortcut.transitions=["step";"back"]) (S.Diagnostics.loop_shortcuts model) in
      assert(shortcut.max_repetitions>=16);
      let state_bits=List.length (S.Model.vars model) in
      let writes=Array.to_list (S.Model.events model)
        |> List.filter (fun (event : S.event) -> List.mem (S.Model.event_id event) shortcut.transitions)
        |> List.concat_map (fun (event : S.event) -> S.Model.event_write_set event)
        |> List.sort_uniq Int.compare in
      assert(shortcut.variables=state_bits+2*List.length writes);
      if padding>0 then begin
        assert(state_bits>85 && shortcut.variables<=256);
        assert(Array.length (S.Model.current_bits (S.Model.fields model).(reserve_start))>0);
        assert(Array.for_all (fun v -> not (List.mem v writes)) (S.Model.current_bits (S.Model.fields model).(reserve_start)));
        let isolated=S.Diagnostics.with_fresh_metrics model in
        let image,powers,_=
          match S.Explore.make_loop_shortcuts ~check:(fun () -> ())
                  ~and_exists_bounded:B.and_exists_bounded isolated with
          | [loop] -> loop
          | _ -> failwith "expected one repeated loop" in
        let initial=Petri.initial net in
        let blocked=Petri.fire (Petri.transition net "spend0") initial in
        let other=Petri.fire (Petri.transition net "spend1") initial in
        let source=S.Arithmetic.any (List.map (S.Model.marking model) [initial;blocked;other]) in
        let step=Petri.transition net "step" and back=Petri.transition net "back" in
        let repeat marking =
          List.fold_left (fun state () -> Petri.fire back (Petri.fire step state)) marking
            (List.init shortcut.max_repetitions (fun _ -> ())) in
        let expected=S.Arithmetic.any (List.map (fun marking -> S.Model.marking model (repeat marking)) [initial;other]) in
        assert(B.equals (Option.get (image source (List.hd powers))) expected);
        Printf.printf "Shared loop frames (%s, %s): %d state bits, %d composition variables\n"
          relation order state_bits shortcut.variables
      end)
    ["local","auto","transition-interleaved";"local","shared","bit-interleaved";"global","auto","transition-interleaved"]

let case_1 () =
 test_loop_shortcuts 0;
 test_loop_shortcuts 6;
 let net=Pnml.parse "../data_mcc/fixtures/cycle.pnml" in compare net Z.one;
 Config.validate Config.defaults;
 expect_status Unsupported(fun()->Config.validate {Config.defaults with order="pnml"});
 let body="<place id='a'><initialMarking><text>1</text></initialMarking></place><place id='b'/><place id='c'/><place id='d'/><transition id='ab'/><transition id='bc'/><transition id='cd'/><transition id='da'/><transition id='sink'/><arc id='a1' source='a' target='ab'/><arc id='a2' source='ab' target='b'/><arc id='a3' source='b' target='bc'/><arc id='a4' source='bc' target='c'/><arc id='a5' source='c' target='cd'/><arc id='a6' source='cd' target='d'/><arc id='a7' source='d' target='da'/><arc id='a8' source='da' target='a'/><arc id='a9' source='a' target='sink'/><toolspecific tool='nupn' version='1.1'><structure units='1' root='u' safe='true'><unit id='u'><places>a b c d</places><subunits/></unit></structure></toolspecific>" in
 temp (wrap body)(fun path->let net=Pnml.parse path in compare ~encodings:["binary";"one-hot";"nupn"] net Z.one;
   List.iter(fun order->let model=S.Compile.compile net {Config.defaults with workers=1;encoding="nupn";order} in assert(B.count_exact (S.Model.vars model) (S.Explore.explore model)="5"))["transition-interleaved";"interaction";"nupn";"leaf-6";"hybrid"];
   let result=Solver.run_pt path {Config.defaults with auto_strat=true;workers=1} in
   let open Yojson.Safe.Util in
   let selected=member "auto_strategy" result in
   assert(member "states" result=`String "5");
   assert(member "reason" selected=`String "certified_nupn");
   assert(member "relation" (member "options" selected)=`String "groups-fixed-mask"));
 let fork="<place id='a'><initialMarking><text>1</text></initialMarking></place><place id='b'/><place id='c'/><transition id='fork'/><arc id='a1' source='a' target='fork'/><arc id='a2' source='fork' target='b'/><arc id='a3' source='fork' target='c'/>" in
 let units="<toolspecific tool='nupn'><structure units='3' root='u' safe='true'><unit id='u'><places>a</places><subunits>v w</subunits></unit><unit id='v'><places>b</places><subunits/></unit><unit id='w'><places>c</places><subunits/></unit></structure></toolspecific>" in
 temp (wrap(fork^units))(fun path->compare ~encodings:["nupn"] (Pnml.parse path) Z.one);
 temp (wrap(fork^"<arc id='a4' source='fork' target='a'/>"^units))(fun path->
   expect_status Unsupported(fun()->Nupn.groups ~certificate:true (Pnml.parse path)));

 let pair_places="<place id='a'><initialMarking><text>1</text></initialMarking></place><place id='b'><initialMarking><text>1</text></initialMarking></place><place id='c'/><place id='d'/>" in
 let pair_moves="<transition id='ac'/><transition id='bd'/><transition id='ca'/><arc id='a1' source='a' target='ac'/><arc id='a2' source='ac' target='c'/><arc id='a3' source='b' target='bd'/><arc id='a4' source='bd' target='d'/><arc id='a5' source='c' target='ca'/><arc id='a6' source='ca' target='a'/>" in
 let idle_places=String.concat "" (List.init 4(fun i->Printf.sprintf "<place id='p%d'/>" i)) in
 let idle_units=String.concat "" (List.init 4(fun i->
   Printf.sprintf "<unit id='i%d'><places>p%d</places><subunits/></unit>" i i)) in
 let pair_units="<toolspecific tool='nupn'><structure units='8' root='u'><unit id='u'><places>a</places><subunits>v w x i0 i1 i2 i3</subunits></unit><unit id='v'><places>b</places><subunits/></unit><unit id='w'><places>c</places><subunits/></unit><unit id='x'><places>d</places><subunits/></unit>"^idle_units^"</structure></toolspecific>" in
 temp (wrap(pair_places^idle_places^pair_moves^pair_units))(fun path->
   let net=Pnml.parse path in
   let config={Config.defaults with encoding="nupn";order="force";workers=1} in
   Config.validate config;
   let model=S.Compile.compile net config in
   assert(Array.map(fun (f:S.field)->(S.Model.current_bits f).(0))(S.Model.fields model)=[|0;4;2;6;8;10;12;14|]);
   List.iter(fun (relation,count)->
     let config={config with relation} in
     Config.validate config;
     let model=S.Compile.compile net config in
     assert(List.length(Option.get (S.Model.relation_partitions model))=count))
     ["groups-same-write",2;"groups",2];
   List.iter(fun relation_group_divisor->
     let config={config with relation="groups";relation_group_divisor} in
     Config.validate config;
     let model=S.Compile.compile net config in
     let partitions=List.length(Option.get (S.Model.relation_partitions model)) in
     assert(partitions>=2 && partitions<=Array.length net.transitions);
     assert(B.count_exact (S.Model.vars model) (S.Explore.explore model)="4"))[3;4];
   expect_status Invalid_input(fun()->Config.validate {config with relation_group_divisor=0});
   compare ~encodings:["nupn"] ~order:"force"
     ~relations:["local";"global";"groups-same-write";"groups"] net Z.one;
   let fixed={config with relation="groups-fixed-mask";relation_group_divisor=4} in
   Config.validate fixed;
   let grouped=S.Compile.compile net fixed in
   let masks=List.map(fun ((move:S.transfer),_)->B.VarsSet.elements (S.Model.transfer_source move))
     (Option.get (S.Model.relation_partitions grouped)) in
   assert(masks=[[6;4;2;0];[6;4;2;0];[6;4;2;0]]);
   let profile=S.Diagnostics.create_bfs_profile ignore in
   let reached=S.Explore.explore ~profile grouped in
   assert(B.count_exact (S.Model.vars grouped) reached="4");
   assert(S.Diagnostics.rename_calls profile=(S.Diagnostics.rounds grouped));
   assert((S.Diagnostics.images grouped)=List.length masks*S.Diagnostics.rename_calls profile);
   compare ~encodings:["nupn"] ~order:"force" ~relation_group_divisor:4
     ~relations:["groups";"groups-fixed-mask"] net Z.one);
 expect_status Unsupported(fun()->Config.validate {Config.defaults with order="force"});

 temp (wrap "<place id='p'><initialMarking><text>123456789012345678901234567890</text></initialMarking></place><transition id='t'/><arc id='a' source='p' target='t'><inscription><text>2</text></inscription></arc><arc id='b' source='p' target='t'/>") (fun p->
  let n=Pnml.parse p in assert(Z.equal (Petri.pre n.transitions.(0) 0) (Z.of_int 3));assert(Z.numbits n.places.(0).initial>64));
 temp (wrap "<place id='p'/><place id='p'/>") (fun p->expect_status Invalid_input (fun()->Pnml.parse p));
 temp (wrap "<place id='p'/><transition id='t'/><arc id='a' source='missing' target='t'/>") (fun p->expect_status Invalid_input(fun()->Pnml.parse p));
 temp (wrap "<referencePlace id='r' ref='p'/>") (fun p->expect_status Invalid_input(fun()->Pnml.parse p));
 temp (wrap "<page id='nested'><arc id='a' source='rp' target='rt'/><referencePlace id='rp' ref='p'/><referenceTransition id='rt' ref='t'/></page><place id='p'/><transition id='t'/><arc id='b' source='p' target='t'/>") (fun p->
  let net=Pnml.parse p in
  assert(Z.equal (Petri.pre net.transitions.(0) 0) (Z.of_int 2)));
 temp (wrap "<place id='p'/><transition id='t'/><arc id='a' source='t' target='p'/>") (fun p->
  let n=Pnml.parse p in
  expect_status Bound_exceeded(fun()->Explicit.explore ~bound:Z.one n);
  let m=S.Compile.compile n {Config.defaults with workers=1} in expect_status Bound_exceeded(fun()->S.Explore.explore m));
 (* Source, sink, loop and empty transitions, with weighted conserved tokens. *)
 let places=Array.init 3(fun i->({Petri.id="p"^string_of_int i;initial=if i=0 then Z.of_int 3 else Z.zero}:Petri.place)) in
 let mk id pre post=Petri.transition_of_arrays id (Array.map Z.of_int pre) (Array.map Z.of_int post) in
 let n={Petri.places;transitions=[|mk "a" [|2;0;0|] [|0;1;1|];mk "b" [|0;1;1|] [|2;0;0|];mk "noop" [|0;0;0|] [|0;0;0|]|];metadata=[]} in compare n (Z.of_int 3);
 (* Deterministic random conservative nets; both encodings are compared as sets. *)
 let rng=Random.State.make [|2026|] in
 for _=1 to 30 do
  let places=Array.init 4(fun i->({Petri.id="p"^string_of_int i;initial=if i=0 then Z.of_int 2 else Z.zero}:Petri.place)) in
  let transitions=Array.init 5(fun i->let a=Random.State.int rng 4 and b=Random.State.int rng 4 in
   let pre=Array.make 4 Z.zero and post=Array.make 4 Z.zero in pre.(a)<-Z.one;post.(b)<-Z.one;
   Petri.transition_of_arrays ("t"^string_of_int i) pre post) in
  compare {Petri.places;transitions;metadata=[]} (Z.of_int 2)
 done;
 let oversized={net with places=Array.init 129(fun i->({Petri.id=string_of_int i;initial=Z.zero}:Petri.place));transitions=[||]} in
 let unreduced=S.Compile.compile oversized {Config.defaults with reduction="none"} in
 assert(S.Model.required_variables unreduced>256);
 assert(B.count_exact (S.Model.vars unreduced)(S.Model.initial unreduced)="1");
 let cm=S.Compile.compile oversized Config.defaults in assert((S.Model.vars cm)=[]);assert(B.count_exact (S.Model.vars cm)(S.Explore.explore cm)="1");
 let m=S.Compile.compile net {Config.defaults with workers=1} in let r=S.Explore.explore m in
 let check()=() in
 assert(B.equals r (P.evaluate ~check m r (Property.AG(Property.EF(Property.Fireable["go"])))));
 let deadnet={net with transitions=[||]} in let dm=S.Compile.compile deadnet {Config.defaults with workers=1} in let dr=S.Explore.explore dm in
 assert(B.equals dr (P.evaluate ~check dm dr (Property.EG Property.Deadlock)));
 assert(B.equals B.f (P.evaluate ~check dm dr (Property.AF(Property.Neg Property.Deadlock))));
 assert(B.equals dr (P.evaluate ~check dm dr (Property.AX Property.True)));
 assert(B.equals B.f (P.evaluate ~check dm dr (Property.EX Property.True)));
 print_endline "MCC: PNML, explicit/symbolic sets, images, preimages, bounds and CTL passed"


let run () =
  case_1 ()
