open Lib_mcc

(* Direct unit tests initialize the native manager before the MCC solver
   can configure its memory budget. Keep an explicit override available. *)
let () =
  if Sys.getenv_opt "ROBDD_C68MT_MEMORY_LIMIT"=None then
    Unix.putenv "ROBDD_C68MT_MEMORY_LIMIT" "2GiB"

module B=Robdds.C68MT.Make(struct let workers=1 let segments=64 end)(Symbolic.V)
module S=Symbolic.Make(B)
module P=Property.Make(B)
let expect_status status f=try ignore(f());failwith "expected failure" with Status.Error(s,_) when s=status->()
let temp text f=let p=Filename.temp_file "mcc-test" ".xml" in
 Fun.protect ~finally:(fun()->Sys.remove p) (fun()->let ch=open_out p in output_string ch text;close_out ch;f p)
let wrap body="<pnml xmlns='http://www.pnml.org/version-2009/grammar/pnml'><net id='n' type='http://www.pnml.org/version-2009/grammar/ptnet'><page id='page'>"^body^"</page></net></pnml>"
let compare ?(encodings=["binary";"one-hot"]) ?(order="transition-interleaved")
 ?(relations=["local";"partitioned";"global"]) ?(relation_group_divisor=2) net bound =
 let graph=Explicit.explore ~bound net in
 List.iter(fun representation->List.iter(fun encoding->List.iter(fun relation->List.iter(fun strategy->
  if List.mem relation ["local";"partitioned"] || List.mem strategy ["bfs-frontier";"bfs-reached"] then begin
  let config={Config.defaults with bounds="uniform";bound;encoding;order;strategy;relation;relation_group_divisor;representation;workers=1} in
  let model=S.compile net config in
  let reached=S.explore model in
  if B.count_exact (S.vars model) reached<>string_of_int(Array.length graph.states) then failwith(Printf.sprintf "%s %s %s %s: got %s expected %d" encoding representation relation strategy (B.count_exact (S.vars model) reached) (Array.length graph.states));
  let oracle=S.any(Array.to_list(Array.map(S.marking model) graph.states)) in
  assert(B.equals reached oracle);
  if strategy="bfs-frontier" && relation="local" then begin
    let ids=Array.to_list(Array.map(fun (p:Petri.place)->p.id)net.places) in
    let constants=[Z.minus_one;Z.zero;bound;Z.succ(Z.mul bound (Z.of_int(List.length ids)))] in
    let formulas=List.concat_map(fun n->[Property.Le(Property.Tokens ids,Property.Constant n);Property.Le(Property.Constant n,Property.Tokens ids)])constants in
    let formulas=Property.Fireable(Array.to_list(Array.map(fun (t:Petri.transition)->t.id)net.transitions))::formulas in
    List.iter(fun formula->
      let expected=Array.to_list(Array.map(fun marking->if Property.atom net marking formula then S.marking model marking else B.f)graph.states) |> S.any in
      assert(B.equals expected (P.evaluate ~check:(fun()->()) model reached formula)))formulas
  end;

  let dead=Array.to_list(Array.mapi(fun i edges->if edges=[] then S.marking model graph.states.(i) else B.f) graph.edges) |> S.any in
  assert(B.equals dead (S.deadlocks model reached));
  (match S.witness model ~reached ~target:dead with
   | None->assert(B.equals dead B.f)
   | Some(transitions,markings)->
     assert(List.hd markings=Petri.initial net);
     let rec replay states steps=match states,steps with
      | a::(b::_ as rest),id::ids->assert(Petri.fire(Petri.transition net id)a=b);replay rest ids
      | [last],[]->assert(Petri.successors net last=[])
      | _->failwith "invalid witness length" in replay markings transitions);

  Array.iteri(fun i marking->
    let state=S.marking model marking in
    let expected=List.map(fun (_,j)->S.marking model graph.states.(j)) graph.edges.(i) |> S.any in
    assert(B.equals (S.post model state) expected);
    let pred=Array.to_list(Array.mapi(fun j es->if List.exists(fun (_,target)->target=i) es then S.marking model graph.states.(j) else B.f) graph.edges) |> S.any in
    assert(B.equals (B.(&&&) reached (S.pre model state)) pred);
    if strategy="bfs-frontier" then
      List.iter(fun source->
        assert(B.equals (S.pre ~source model state) (B.(&&&) source pred)))
        [(S.initial model);B.(&&&) reached (B.not' (S.initial model));state]) graph.states
 end) ["bfs-frontier";"bfs-reached";"chaining";"delta-worklist";"block-closure";"block-delta";"hierarchical-closure"]) relations) encodings) ["auto";"relation"]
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
      let model=S.compile net config in
      let expected=S.any (Array.to_list (Array.map (S.marking model) explicit.states)) in
      let on_states states=assert(B.(equals f (states &&& not' expected))) in
      let reached=S.explore ~on_states ~and_exists_bounded:B.and_exists_bounded model in
      let deadlocks=S.any (Array.to_list (Array.mapi (fun i edges ->
          if edges=[] then S.marking model explicit.states.(i) else B.f) explicit.edges)) in
      assert(B.equals reached expected);
      assert(B.equals (S.deadlocks model reached) deadlocks);
      assert((S.shortcut_images model)>0);
      let shortcut=List.find (fun (shortcut : S.loop_shortcut) ->
          shortcut.transitions=["step";"back"]) (S.loop_shortcuts model) in
      assert(shortcut.max_repetitions>=16);
      let state_bits=List.length (S.vars model) in
      let writes=Array.to_list (S.events model)
        |> List.filter (fun (event : S.event) -> List.mem (S.event_id event) shortcut.transitions)
        |> List.concat_map (fun (event : S.event) -> S.event_write_set event)
        |> List.sort_uniq Int.compare in
      assert(shortcut.variables=state_bits+2*List.length writes);
      if padding>0 then begin
        assert(state_bits>85 && shortcut.variables<=256);
        assert(Array.length (S.current_bits (S.fields model).(reserve_start))>0);
        assert(Array.for_all (fun v -> not (List.mem v writes)) (S.current_bits (S.fields model).(reserve_start)));
        let isolated=S.with_fresh_metrics model in
        let image,powers,_=
          match S.make_loop_shortcuts ~check:(fun () -> ())
                  ~and_exists_bounded:B.and_exists_bounded isolated with
          | [loop] -> loop
          | _ -> failwith "expected one repeated loop" in
        let initial=Petri.initial net in
        let blocked=Petri.fire (Petri.transition net "spend0") initial in
        let other=Petri.fire (Petri.transition net "spend1") initial in
        let source=S.any (List.map (S.marking model) [initial;blocked;other]) in
        let step=Petri.transition net "step" and back=Petri.transition net "back" in
        let repeat marking =
          List.fold_left (fun state () -> Petri.fire back (Petri.fire step state)) marking
            (List.init shortcut.max_repetitions (fun _ -> ())) in
        let expected=S.any (List.map (fun marking -> S.marking model (repeat marking)) [initial;other]) in
        assert(B.equals (Option.get (image source (List.hd powers))) expected);
        Printf.printf "Shared loop frames (%s, %s): %d state bits, %d composition variables\n"
          relation order state_bits shortcut.variables
      end)
    ["local","auto","transition-interleaved";"local","shared","bit-interleaved";"global","auto","transition-interleaved"]

let () =
 test_loop_shortcuts 0;
 test_loop_shortcuts 6;
 let net=Pnml.parse "../data_mcc/fixtures/cycle.pnml" in compare net Z.one;
 Config.validate Config.defaults;
 expect_status Unsupported(fun()->Config.validate {Config.defaults with order="pnml"});
 let body="<place id='a'><initialMarking><text>1</text></initialMarking></place><place id='b'/><place id='c'/><place id='d'/><transition id='ab'/><transition id='bc'/><transition id='cd'/><transition id='da'/><transition id='sink'/><arc id='a1' source='a' target='ab'/><arc id='a2' source='ab' target='b'/><arc id='a3' source='b' target='bc'/><arc id='a4' source='bc' target='c'/><arc id='a5' source='c' target='cd'/><arc id='a6' source='cd' target='d'/><arc id='a7' source='d' target='da'/><arc id='a8' source='da' target='a'/><arc id='a9' source='a' target='sink'/><toolspecific tool='nupn' version='1.1'><structure units='1' root='u' safe='true'><unit id='u'><places>a b c d</places><subunits/></unit></structure></toolspecific>" in
 temp (wrap body)(fun path->let net=Pnml.parse path in compare ~encodings:["binary";"one-hot";"nupn"] net Z.one;
   List.iter(fun order->let model=S.compile net {Config.defaults with workers=1;encoding="nupn";order} in assert(B.count_exact (S.vars model) (S.explore model)="5"))["transition-interleaved";"interaction";"nupn";"leaf-6";"hybrid"];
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
   let model=S.compile net config in
   assert(Array.map(fun (f:S.field)->(S.current_bits f).(0))(S.fields model)=[|0;4;2;6;8;10;12;14|]);
   List.iter(fun (relation,count)->
     let config={config with relation} in
     Config.validate config;
     let model=S.compile net config in
     assert(List.length(Option.get (S.relation_partitions model))=count))
     ["groups-same-write",2;"groups",2];
   List.iter(fun relation_group_divisor->
     let config={config with relation="groups";relation_group_divisor} in
     Config.validate config;
     let model=S.compile net config in
     let partitions=List.length(Option.get (S.relation_partitions model)) in
     assert(partitions>=2 && partitions<=Array.length net.transitions);
     assert(B.count_exact (S.vars model) (S.explore model)="4"))[3;4];
   expect_status Invalid_input(fun()->Config.validate {config with relation_group_divisor=0});
   compare ~encodings:["nupn"] ~order:"force"
     ~relations:["local";"global";"groups-same-write";"groups"] net Z.one;
   let fixed={config with relation="groups-fixed-mask";relation_group_divisor=4} in
   Config.validate fixed;
   let grouped=S.compile net fixed in
   let masks=List.map(fun ((move:S.transfer),_)->B.VarsSet.elements (S.transfer_source move))
     (Option.get (S.relation_partitions grouped)) in
   assert(masks=[[6;4;2;0];[6;4;2;0];[6;4;2;0]]);
   let profile=S.create_bfs_profile ignore in
   let reached=S.explore ~profile grouped in
   assert(B.count_exact (S.vars grouped) reached="4");
   assert(S.rename_calls profile=(S.rounds grouped));
   assert((S.images grouped)=List.length masks*S.rename_calls profile);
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
  let m=S.compile n {Config.defaults with workers=1} in expect_status Bound_exceeded(fun()->S.explore m));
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
 expect_status Unsupported(fun()->S.compile oversized {Config.defaults with reduction="none"});
 let cm=S.compile oversized Config.defaults in assert((S.vars cm)=[]);assert(B.count_exact (S.vars cm)(S.explore cm)="1");
 let m=S.compile net {Config.defaults with workers=1} in let r=S.explore m in
 let check()=() in
 assert(B.equals r (P.evaluate ~check m r (Property.AG(Property.EF(Property.Fireable["go"])))));
 let deadnet={net with transitions=[||]} in let dm=S.compile deadnet {Config.defaults with workers=1} in let dr=S.explore dm in
 assert(B.equals dr (P.evaluate ~check dm dr (Property.EG Property.Deadlock)));
 assert(B.equals B.f (P.evaluate ~check dm dr (Property.AF(Property.Neg Property.Deadlock))));
 assert(B.equals dr (P.evaluate ~check dm dr (Property.AX Property.True)));
 assert(B.equals B.f (P.evaluate ~check dm dr (Property.EX Property.True)));
 print_endline "MCC: PNML, explicit/symbolic sets, images, preimages, bounds and CTL passed"

let explicit_ctl net graph formula =
 let n=Array.length graph.Explicit.states in
 let map=Array.map and map2=Array.map2 in
 let pre values=Array.map(fun es->List.exists(fun (_,j)->values.(j))es)graph.edges in
 let ax values=Array.map(fun es->es<>[] && List.for_all(fun (_,j)->values.(j))es)graph.edges in
 let fix init fn=let rec loop old=let next=fn old in if old=next then next else loop next in loop init in
 let rec eval =function
 | (Property.True|False|Deadlock|Fireable _|Le _) as f->Array.map(fun m->Property.atom net m f)graph.states
 | Neg f->map not(eval f) | And fs->List.fold_left(fun a f->map2(&&)a(eval f))(Array.make n true)fs
 | Or fs->List.fold_left(fun a f->map2(||)a(eval f))(Array.make n false)fs
 | EX f->pre(eval f) | AX f->Array.map(fun es->List.for_all(fun (_,j)->(eval f).(j))es)graph.edges
 | EF f->let p=eval f in fix p(fun z->map2(||)p(pre z))
 | AF f->let p=eval f in fix p(fun z->map2(||)p(ax z))
 | EG f->let p=eval f in fix(Array.make n true)(fun z->Array.mapi(fun i v->v && (graph.edges.(i)=[] || (pre z).(i)))p)
 | AG f->let p=eval f in fix(Array.make n true)(fun z->Array.mapi(fun i v->v && (graph.edges.(i)=[] || (ax z).(i)))p)
 | EU(a,b)->let a=eval a and b=eval b in fix b(fun z->map2(||)b(map2(&&)a(pre z)))
 | AU(a,b)->let a=eval a and b=eval b in fix b(fun z->map2(||)b(map2(&&)a(ax z))) in eval formula
let ()=
 let net=Pnml.parse "../data_mcc/fixtures/cycle.pnml" in
 List.iter(fun net->
 let graph=Explicit.explore ~bound:Z.one net in
 let model=S.compile net {Config.defaults with workers=1} in let reached=S.explore model in
 let open Property in
 let a=Le(Tokens["p"],Constant Z.zero) in
 let formulas=[EX a;AX a;EF a;AF a;EG a;AG a;EU(True,a);AU(True,a);AG(EF a);AF(AG a);EG(AF a);Neg(EX True);AX True;AG True;EU(a,Deadlock);AU(a,Deadlock)] in
 List.iter(fun formula->
  let truth=explicit_ctl net graph formula in
  let expected=Array.to_list(Array.mapi(fun i yes->if yes then S.marking model graph.states.(i) else B.f)truth) |> S.any in
  assert(B.equals expected (P.evaluate ~check:(fun()->()) model reached formula));
  assert(P.holds_initial ~check:(fun()->()) model reached formula=truth.(0));
  assert(P.holds_initial_from_domain ~check:(fun()->()) model formula=truth.(0))
 )formulas
 ) [net;{net with transitions=Array.sub net.transitions 0 1};{net with transitions=[||]}];
 print_endline "CTL fixed points agree with the independent explicit evaluator"

let ()=
 let initial=Z.shift_left Z.one 80 in
 let net={Petri.places=[|{id="large";initial}|];transitions=[||];metadata=[]} in
 let model=S.compile net {Config.defaults with workers=1;bound=initial} in
 let reached=S.explore model in
 List.iter(fun n->List.iter(fun formula->
   let expected=if Property.atom net (Petri.initial net) formula then reached else B.f in
   assert(B.equals expected(P.evaluate ~check:(fun()->())model reached formula)))
   [Property.Le(Property.Tokens["large"],Property.Constant n);Property.Le(Property.Constant n,Property.Tokens["large"])])
 [Z.pred initial;initial;Z.succ initial];
 print_endline "Aggregated symbolic predicates preserve exact large integers"

let () =
 let open Property in
 let fixed=Z.shift_left Z.one 80 in
 let ids=[|"a";"b";"c";"d";"u";"v";"w";"stock";"fixed"|] in
 let places=Array.mapi(fun i id->
   let initial=match i with 0|4->Z.one | 7->Z.of_int 3 | 8->fixed | _->Z.zero in
   {Petri.id;initial})ids in
 let arc i=if i<0 then [] else [i,Z.one] in
 let move id a b=Petri.Arcs.transition id (arc a) (arc b) in
 let transitions=[|move "ab" 0 1;move "bc" 1 2;move "cd" 2 3;move "da" 3 0;
   move "uv" 4 5;move "vw" 5 6;move "wu" 6 4;move "drop" 6 (-1);move "drain" 7 (-1)|] in
 let net={Petri.places;transitions;metadata=[]} in
 let constant n=Constant(Z.of_int n) in
 let exact=Tokens["a";"b";"c";"d"] and optional=Tokens["u";"v";"w"] in
 let formulas=[Le(exact,constant 1);Le(constant 1,exact);
   Le(Tokens["a";"b";"c";"d";"d";"c";"b";"a"],constant 1);
   Le(Tokens["a";"a";"b"],Tokens["c";"d"]);Le(optional,constant 0);
   Le(Difference(optional,Tokens["stock";"stock"]),constant (-2));
   Le(Sum[Tokens["fixed";"fixed"];Tokens["stock"]],Sum[Constant(Z.mul (Z.of_int 2) fixed);Tokens["u"]]);
   Le(Product[Tokens["stock"];Tokens["stock"]],constant 4)] in
 let bounds=["empty",[];"exact-group",["a";"b";"c";"d"];
   "exclusive-pair",["a";"b"];"optional-group",["u";"v";"w"];
   "large-weighted-sum",["stock";"stock";"fixed";"fixed";"c"]] in
 let graph=Explicit.explore ~bound:fixed net in
 List.iter(fun encoding->
   let model=S.compile net {Config.defaults with encoding;workers=1} in
   let groups=(Reduction.groups (Option.get (S.reduction model))) in
   assert(Array.exists(fun (g:Reduction.group)->g.kind=Exclusive && g.exact)groups);
   assert(Array.exists(fun (g:Reduction.group)->g.kind=Exclusive && not g.exact)groups);
   let reached=S.explore model in
   List.iter(fun formula->
     let expected=Array.to_list graph.states |> List.filter_map(fun marking->
       if atom net marking formula then Some(S.marking model marking) else None) |> S.any in
     assert(B.equals expected (P.evaluate ~check:ignore model reached formula))
   )formulas;
   let expected=List.map(fun (id,places)->
     id,Array.fold_left(fun maximum marking->
       Z.max maximum (eval_integer net marking (Tokens places)))Z.zero graph.states
   )bounds in
   assert(P.upper_bounds ~check:ignore model reached bounds=expected)
 )["binary";"one-hot"];
 print_endline "Token counts use certified exclusive groups and preserve signed comparisons"

let () =
 let place i initial=({Petri.id="r"^string_of_int i;initial=Z.of_int initial}:Petri.place) in
 let transition id pre post=Petri.transition_of_arrays id (Array.map Z.of_int pre) (Array.map Z.of_int post) in
 let net places transitions={Petri.places;transitions;metadata=[]} in
 (* A conserved pair reconstructs the eliminated counter, including values >1. *)
 let pair=net [|place 0 3;place 1 0;place 2 5|] [|
   transition "move" [|1;0;5|] [|0;1;5|];transition "back" [|0;1;5|] [|1;0;5|]|] in
 compare pair (Z.of_int 15);
 let model=S.compile pair {Config.defaults with bound=Z.of_int 15;workers=1} in
 assert(List.length (S.vars model)=2);
 let reduction=Option.get (S.reduction model) in
 assert((Reduction.constants reduction).(2)=Some(Z.of_int 5));
 assert(Z.equal (Reduction.bounds reduction).(0)(Z.of_int 3));
 let graph=Explicit.explore ~bound:(Z.of_int 15) pair and reached=S.explore model in
 B.iter(fun bindings->
   let marking=S.decode model(fun v->List.assoc v bindings) in
   assert(Array.exists((=)marking)graph.states);
   Array.iteri(fun i (p:Petri.place)->
     let formula=Property.Le(Property.Tokens[p.id],Property.Constant marking.(i)) in
     let satisfied=P.evaluate ~check:(fun()->()) model reached formula in
     assert(not(B.equals B.f (B.(&&&) (S.marking model marking) satisfied)))
   )pair.places
 )(S.vars model) reached;
 (* Four places with one token: exact conservation removes the empty code. *)
 let ring n=net (Array.init n(fun i->place i (if i=0 then 1 else 0)))
   (Array.init n(fun i->let pre=Array.make n 0 and post=Array.make n 0 in
    pre.(i)<-1;post.((i+1)mod n)<-1;transition(string_of_int i)pre post)) in
 let large=ring 130 in
 let model=S.compile large {Config.defaults with workers=1} in
 assert((S.required_variables model)=8);
 assert(B.count_exact (S.vars model)(S.explore model)="130");
 expect_status Unsupported(fun()->S.compile large {Config.defaults with reduction="none"});
 (* A single transition changes two independent conserved pairs. The automatic
    discovery must prove exclusivity without relying on NUPN metadata. *)
 let coupled=net [|place 0 1;place 1 0;place 2 1;place 3 0|] [|
  transition "go" [|1;0;1;0|] [|0;1;0;1|];transition "back" [|0;1;0;1|] [|1;0;1;0|]|] in
 compare coupled (Z.of_int 7);
 let r=Reduction.analyze coupled {Config.defaults with bound=Z.of_int 7} in
 assert(Z.equal (Reduction.after r)(Z.of_int 2));
 (* No conservation certificate for independent token producers. *)
 let sources=net(Array.init 257(fun i->place i 0))
   (Array.init 257(fun i->let post=Array.make 257 0 in post.(i)<-1;transition(string_of_int i)(Array.make 257 0)post)) in
 let r=Reduction.analyze sources Config.defaults in assert(Z.equal (Reduction.after r)(Z.of_int 514));
 expect_status Unsupported(fun()->S.compile sources Config.defaults);
 let fixed=net [|place 0 2|] [|transition "disabled" [|3|] [|3|];transition "noop" [|0|] [|0|]|] in
 compare fixed (Z.of_int 3);
 let too_high=net [|place 0 2|] [||] in
 expect_status Bound_exceeded(fun()->S.compile too_high {Config.defaults with bounds="uniform"});
 let source_initial=net [|place 0 2|] [|transition "grow" [|0|] [|1|]|] in
 let growing=S.compile source_initial Config.defaults in
 assert((Reduction.bounds (Option.get (S.reduction growing))).(0)=Z.of_int 2);
 expect_status Bound_exceeded(fun()->S.explore growing);
 expect_status Bound_exceeded(fun()->S.compile source_initial {Config.defaults with bounds="uniform"});
 let constant_auto=S.compile too_high Config.defaults in
 assert(B.count_exact (S.vars constant_auto)(S.explore constant_auto)="1");
 assert(S.decode constant_auto(fun _->false)=[|Z.of_int 2|]);
 print_endline "Structural reductions: reconstruction, bounds, exclusivity, constants and capacity passed"

let () =
 (* Generic direct assignments and disjoint cases, across compact leaf levels. *)
 let vars=[5;6;7] in
 let cube number=S.all(List.mapi(fun bit var->B.assertvar var (number land (1 lsl bit)<>0))vars) in
 let q=6 and r=7 in
 let copy={S.condition=B.t;overwritten=[q];assigned=B.equal_var q r} in
 let cases=[|{S.condition=B.assertfalse q;overwritten=[q];assigned=B.asserttrue q};
             {S.condition=B.asserttrue q;overwritten=[q];assigned=B.assertfalse q}|] in
 for number=0 to 7 do
   let copied=(number land (lnot 2)) lor (if number land 4<>0 then 2 else 0) in
   assert(B.equals(S.post_simple(cube number)copy)(cube copied));
   assert(B.equals(S.any(Array.to_list(Array.map(S.post_simple(cube number))cases)))(cube(number lxor 2)));
   for target=0 to 7 do
     let belongs=not(B.equals B.f(B.(&&&)(cube number)(S.pre_simple(cube target)copy))) in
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
   let model=S.compile small {Config.defaults with strategy;event_order;event_groups;batch_limit=1;group=2;workers=1} in
   let reached=S.explore model in
   assert(B.count_exact (S.vars model) reached="8");
   assert((S.queue_peak model)<=1);
   if strategy="delta-worklist" then assert((S.merges model)>0)
 ) ["size";"support";"component";"overlap"]) ["pnml";"reverse";"top";"support"])
 ["bfs-frontier";"bfs-reached";"chaining";"delta-worklist";"block-closure";"block-delta";"hierarchical-closure"];
 let interleaved={small with Petri.transitions=
   Array.map(fun i->small.transitions.(i))[|0;2;4;1;3;5|]} in
 let filtered=S.compile interleaved
   {Config.defaults with representation="relation";group=2;workers=1} in
 assert(S.filters_frontier filtered);
 assert(Array.for_all(fun (event:S.event)->not(Symbolic.Deferred.is_val (S.event_relation event)))(S.events filtered));
 let initial=Petri.initial interleaved in
 let on_frontier _ frontier =
   if (S.rounds filtered)=2 then begin
     assert((S.images filtered)=3 && (S.skipped_images filtered)=3);
     assert(Array.for_all(fun (event:S.event)->
       Symbolic.Deferred.is_val (S.event_relation event)=Petri.enabled (Petri.transition interleaved (S.event_id event)) initial)
       (S.events filtered));
     let expected=Petri.successors interleaved initial
       |> List.map(fun (_,marking)->S.marking filtered marking) |> S.any in
     assert(B.equals frontier expected)
   end in
 let reached=S.explore ~on_frontier filtered in
 let oracle=Explicit.explore ~bound:Z.one interleaved in
 assert(B.equals reached (S.any(Array.to_list(Array.map(S.marking filtered)oracle.states))));
 let model=S.compile interleaved
   {Config.defaults with strategy="block-closure";event_groups="overlap";group=2;workers=1} in
 let ids groups=Array.to_list(Array.map(fun events->
   Array.to_list(Array.map(fun (event:S.event)->(S.event_id event))events))groups) in
 assert(ids (S.event_groups model)=[["flip0";"flip1"];["flip2";"flip3"];["flip4";"flip5"]]);
 assert(B.count_exact (S.vars model)(S.explore model)="8");
 let events=Array.mapi(fun i (event:S.event)->
   let reads,writes=match i with
     | 0->[],[0] | 1->[1],[2] | 2->[0],[1] | _->[],[3] in
   S.with_event_supports event ~read_support:reads ~write_set:writes)(Array.sub (S.events model) 0 4) in
 assert(ids(S.overlap_groups ~check:ignore ~variables:4 ~limit:3 events)=
   [["flip0";"flip4";"flip2"];["flip1"]]);
 let large=independent pair_count in
 let model=S.compile large {Config.defaults with strategy="chaining";workers=1} in
 assert((S.required_variables model)=pair_count);
 assert(Array.for_all(fun(e:S.event)->match S.event_update e with S.Simple _->true|_->false)(S.events model));
 assert(B.count_exact (S.vars model)(S.explore model)=Z.to_string(Z.shift_left Z.one pair_count));
 expect_status Unsupported(fun()->S.compile large {Config.defaults with representation="relation";workers=1});
 let pre=[|Z.zero|] and post=[|Z.one|] in
 let unbounded={Petri.places=[|place 0 0|];transitions=[|Petri.transition_of_arrays "grow" pre post|];metadata=[]} in
 List.iter(fun strategy->let model=S.compile unbounded {Config.defaults with strategy;workers=1} in
   expect_status Bound_exceeded(fun()->S.explore model))
 ["bfs-frontier";"bfs-reached";"chaining";"delta-worklist";"block-closure";"block-delta";"hierarchical-closure"];
 print_endline "Direct updates, cases, event orders/groups, bounded delta queue and 200 state variables passed"

let () =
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
   let model=S.compile net {Config.defaults with strategy;workers=1} in
   assert(Array.length (S.events model)=5);
   assert(Array.length (S.explore_events model)=5);
   assert(Array.length (S.image_events model)=4);
   assert(Array.exists(fun (e:S.event)->S.event_id e="reset")(S.image_events model));
   let exact=S.any(Array.to_list(Array.map(S.marking model)graph.states)) in
   let reached=S.explore model in
   assert(B.equals reached exact);
   let after_drop_p=S.marking model (Petri.fire (Petri.transition net "drop-p") (Petri.initial net)) in
   assert(B.equals B.f (P.evaluate ~check:ignore model after_drop_p (Property.Fireable["via-p"])));
   assert(B.equals after_drop_p (P.evaluate ~check:ignore model after_drop_p (Property.Fireable["via-q"])));
   let original=S.any(Array.to_list(Array.map(fun e->S.image model e after_drop_p)(S.events model))) in
   assert(B.equals original (S.post model after_drop_p))
 )["bfs-frontier";"bfs-reached";"chaining";"delta-worklist";"block-closure";"block-delta";"hierarchical-closure"];
 print_endline "Fused assignments preserve original fireability and exact forward images"

let () =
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
 let model=S.compile_prepared ~backend:Config.C68mt plan net profile in
 assert(Array.length (S.event_groups model)=units);
 let reached=S.explore model in
 assert(B.count_exact (S.vars model) reached="256");
 assert(P.upper_bounds ~check:ignore model reached ["same",["p0";"p1"];"different",["p0";"p2"]]
   =["same",Z.one;"different",Z.of_int 2]);
 let reads=List.init units(fun i->2*i,Z.one) in
 let joint=Petri.Arcs.transition "joint-read" reads reads in
 let net={net with transitions=Array.append transitions [|joint|]} in
 let profile,_,reason=Auto_strategy.prepare ~check:ignore net config in
 assert(reason="binary_default" && profile.strategy="bfs-frontier");
 print_endline "Automatic component closure preserves independent blocks and checks cross-component reads"

let () =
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
 assert(S.required_variables (S.compile at_limit config)=256);
 let net=producers 80 in
 let layout=Layout.make net config (Reduction.analyze net config) in
 assert(layout.shared_temporaries);
 expect_status Unsupported(fun()->S.compile net {config with representation="relation"});
 expect_status Unsupported(fun()->S.compile net {config with relation="partitioned"});
 List.iter(fun order->
   let model=S.compile net {config with order} in
   assert(List.length (S.vars model)=160);
   assert((S.required_variables model)=164);
   if order="bit-interleaved" then assert(S.current_bits (S.fields model).(0)=[|0;80|]);
   let initial=S.initial model in
   Array.iteri(fun i event->
     let target=Petri.fire net.transitions.(i) (Petri.initial net) in
     let encoded=S.marking model target in
     assert(B.equals encoded (S.image model event initial));
     assert(B.equals initial (S.preimage model event encoded))
   )(S.events model);
   assert(B.count_exact (S.vars model)(S.post model initial)="81")
 )["transition-interleaved";"bit-interleaved"];
 print_endline "Local relations reuse scratch bits and preserve images and preimages across events"

let () =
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
     let model=S.compile net config in
     assert((match S.event_update (S.events model).(0) with S.Mixed _->true | _->false));
     let markings=Array.map(S.marking model)graph.states in
     let reached=S.any(Array.to_list markings) in
     assert(B.equals reached (S.explore model));
     Array.iteri(fun i marking->
         let successors=List.map(fun (_,j)->markings.(j))graph.edges.(i) |> S.any in
         let predecessors=Array.to_list(Array.mapi(fun j edges->
             if List.exists(fun (_,k)->k=i)edges then markings.(j) else B.f)graph.edges)
             |> S.any in
         assert(B.equals successors (S.post model marking));
         assert(B.equals predecessors (S.pre ~source:reached model marking)))markings)
   ["transition-interleaved";"bit-interleaved"];
 print_endline "Mixed local updates preserve constant targets, forward images and guarded preimages"

let () =
 let places=Array.map(fun (id,n)->{Petri.id;initial=Z.of_int n})
     [|"idle",1;"ready",0;"counter",1|] in
 let transitions=[|
   Petri.Arcs.transition "enter" [0,Z.one] [1,Z.one];
   Petri.Arcs.transition "grow" [1,Z.one] [2,Z.one]
 |] in
 let net=Petri.{places;transitions;metadata=[]} in
 List.iter(fun strategy->List.iter(fun reduction->
     let config={Config.defaults with strategy;reduction;exam="ReachabilityDeadlock";bounds="uniform";workers=1} in
     let too_small=S.compile net config in
     (* Entering ready changes the guard of grow, while the full counter is
        untouched until grow itself fires. *)
     let exception Overflow of Bound.witness in
     (try
        ignore(S.explore ~on_bound_exceeded:(fun witness->raise(Overflow witness)) too_small);
        failwith "overflow check missed a newly enabled transition"
      with Overflow witness->
        assert(witness.transition="grow");
        assert((List.map(fun (v:Bound.violation)->v.place,v.required)witness.violations)
               =[2,Z.of_int 2]));
     let bound=Z.of_int 2 in
     let graph=Explicit.explore ~bound net in
     let model=S.compile net {config with bound} in
     let expected=S.any(Array.to_list(Array.map(S.marking model)graph.states)) in
     assert(B.equals expected (S.explore model)))["none";"structural"])
   ["chaining";"bfs-frontier"];
 print_endline "Local exploration checks successor overflow when a newly enabled guard changes"

let () =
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
   let model=S.compile net {Config.defaults with encoding;representation;strategy;workers=1} in
   let reached=S.explore model in
   let expected=S.any(Array.to_list(Array.map(S.marking model)graph.states)) in
   assert(B.equals reached expected);
   assert(B.count_exact (S.vars model) reached="4");
   assert(B.count_exact (S.vars model)(S.deadlocks model reached)="1");
   (match S.witness model ~reached ~target:(S.deadlocks model reached) with
    | Some(steps,markings)->assert(steps=["drain";"drain";"drain"]);assert(List.hd markings=Petri.initial net)
    | None->assert false)
 ) ["bfs-frontier";"bfs-reached";"chaining";"delta-worklist";"block-closure";"block-delta";"hierarchical-closure"]) ["auto";"relation"]) ["binary";"one-hot"];
 expect_status Bound_exceeded(fun()->S.compile net {Config.defaults with bounds="uniform";bound=Z.one});
 let explicit_limit=Reduction.analyze net {Config.defaults with bounds="uniform";bound=Z.one} in
 assert((Reduction.bounds explicit_limit)=[|Z.one;Z.zero|]);assert((Reduction.initial_floor explicit_limit)=[|false;false|]);
 let huge=Z.shift_left Z.one 128 in
 let large={net with places=[|{id="stock";initial=huge}|];
   transitions=[|Petri.transition_of_arrays "drain" [|Z.one|] [|Z.zero|]|]} in
 let planned=Reduction.analyze large Config.defaults in
 assert(Z.equal (Reduction.bounds planned).(0)huge);assert((Reduction.certified planned).(0));
 expect_status Unsupported(fun()->S.compile large Config.defaults);
 print_endline "Monotone bounds preserve initial markings, explicit caps and native capacity"

let () =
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

let () =
 let z=Z.of_int in
 let transition id pre post=Petri.transition_of_arrays id [|z pre|] [|z post|] in
 let net={Petri.places=[|{id="stock";initial=z 7}|];
   transitions=[|transition "drain" 4 1;transition "read" 2 2|];metadata=[]} in
 compare net (z 7);
 let model=S.compile net {Config.defaults with workers=1} in
 let reduction=Option.get (S.reduction model) in
 assert((Reduction.bounds reduction).(0)=z 7 && (Reduction.certified reduction).(0));
 assert((Reduction.counters reduction).(0).step=z 3 && (Reduction.counters reduction).(0).residue=Z.one);
 assert(List.length (S.vars model)=2);
 assert(B.count_exact (S.vars model) (S.domain model)="3");
 assert(B.equals (S.marking model [|z 2|]) B.f);
 let grow={net with places=[|{id="stock";initial=Z.one}|];transitions=[|transition "grow" 0 6|]} in
 let model=S.compile grow {Config.defaults with bound=z 8;bounds="uniform";workers=1} in
 let successor=S.post model (S.initial model) in
 assert(B.equals successor (S.marking model [|z 7|]));
 let exception Witness of Bound.witness in
 (try S.check_overflow ~on_bound_exceeded:(fun witness->raise(Witness witness)) model successor;
      assert false
  with Witness witness->
    match witness.violations with
    | [{place=0;previous;required;certified=false}]->assert(previous=z 8 && required=z 13)
    | _->assert false);
 print_endline "Counter strides preserve original markings, guards, properties and overflow witnesses"

let () =
 (* Check every encoded marking, including unreachable ones. The weighted
    event connects the third place structurally but cannot fire from total 2. *)
 let net={Petri.places=[|{id="p";initial=Z.of_int 2};{id="q";initial=Z.zero};{id="r";initial=Z.zero}|];
   transitions=[|Petri.transition_of_arrays "move" [|Z.one;Z.zero;Z.zero|] [|Z.zero;Z.one;Z.zero|];
                 Petri.transition_of_arrays "weighted" [|Z.zero;Z.of_int 3;Z.zero|] [|Z.zero;Z.of_int 2;Z.one|]|];metadata=[]} in
 List.iter(fun (encoding,order)->List.iter(fun relation->
   let model=S.compile net {Config.defaults with encoding;order;relation;representation="relation";workers=1} in
   let markings=ref [] in
   B.iter(fun bindings->markings:=S.decode model(fun v->List.assoc v bindings)::!markings)(S.vars model) (S.domain model);
   assert(List.length !markings=6);
   List.iter(fun marking->
     let source=S.marking model marking in
     Array.iter(fun(event:S.event)->let transition=Petri.transition net (S.event_id event) in
       let expected=if Petri.enabled transition marking then S.marking model(Petri.fire transition marking) else B.f in
       assert(B.equals(S.image model event source)expected);
       List.iter(fun target->
         let actual=not(B.equals B.f(B.(&&&)source(S.preimage model event(S.marking model target)))) in
         assert(actual=(Petri.enabled transition marking && Petri.fire transition marking=target))
       )!markings
     )(S.events model)
   )!markings
 ) ["local";"partitioned";"global"]) ["binary","transition-interleaved";"one-hot","transition-interleaved";"binary","bit-interleaved"];
 print_endline "Conserved pivots: exact images and preimages on all valid, including unreachable, markings"

let () =
 let z=Z.of_int in
 let net={Petri.places=[|{id="p";initial=Z.zero};{id="q";initial=z 6}|];
   transitions=[|Petri.transition_of_arrays "step" [|Z.zero;z 6|] [|z 2;z 3|]|];metadata=[]} in
 compare net (z 6);
 let expected=[|[|Z.zero;z 6|];[|z 2;z 3|];[|z 4;Z.zero|]|] in
 List.iter(fun encoding->List.iter(fun relation->List.iter(fun representation->
   let model=S.compile net {Config.defaults with encoding;relation;representation;workers=1} in
   let valid=S.any(Array.to_list(Array.map(S.marking model)expected)) in
   assert(B.equals (S.domain model) valid);
   assert(B.count_exact (S.vars model) valid="3");
   assert(B.count_exact (S.vars model)(S.explore model)="2");
   assert(B.equals B.f(S.marking model [|Z.one;z 4|]));
   Array.iter(fun marking->
     let source=S.marking model marking in
     let successors=Petri.successors net marking |> List.map(fun (_,next)->S.marking model next) |> S.any in
     let predecessors=Array.to_list expected |> List.filter_map(fun previous->
       if List.exists(fun (_,next)->next=marking)(Petri.successors net previous)
       then Some(S.marking model previous) else None) |> S.any in
     assert(B.equals successors (S.post model source));
     assert(B.equals predecessors (S.pre model source));
     assert(B.equals (if Petri.successors net marking=[] then source else B.f) (S.deadlocks model source));
     let formula=Property.Le(Property.Tokens["p"],Property.Constant (z 2)) in
     assert(B.equals (if Property.atom net marking formula then source else B.f)
       (P.evaluate ~check:(fun()->()) model source formula))
   )expected
 )["auto";"relation"])["local";"partitioned";"global"])["binary";"one-hot"];
 let large=Z.shift_left Z.one 80 in
 let large_net={net with places=[|{id="p";initial=large};{id="q";initial=Z.zero}|];
   transitions=[|Petri.transition_of_arrays "step" [|large;Z.zero|] [|Z.zero;z 3|]|]} in
 compare large_net large;
 let model=S.compile large_net {Config.defaults with workers=1} in
 assert(B.count_exact (S.vars model) (S.domain model)="2");
 assert((S.required_variables model)<=4);
 print_endline "Rational reconstructions enforce divisibility and preserve large exact coefficients"

let () =
 let z=Z.of_int in
 let transition id pre post=Petri.transition_of_arrays id (Array.map z pre) (Array.map z post) in
 let net={Petri.places=[|{id="p";initial=z 6};{id="q";initial=Z.zero};{id="r";initial=Z.zero}|];
   transitions=[|transition "two" [|2;0;0|] [|0;1;0|];
                 transition "three" [|3;0;0|] [|0;0;1|];
                 transition "read" [|2;0;0|] [|2;0;0|]|];metadata=[]} in
 compare net (z 6);
 List.iter(fun encoding->
   let model=S.compile net {Config.defaults with encoding;workers=1} in
   assert(List.mem_assoc 0 (Reduction.equations (Option.get (S.reduction model))));
   let reached=S.explore model in
   assert(not(S.token_bits_cached model 0));
   let formula=Property.Le(Property.Tokens["p"],Property.Constant (z 2)) in
   let expected=Explicit.explore ~bound:(z 6) net in
   let count=Array.fold_left(fun count marking->
     if Property.atom net marking formula then count+1 else count)0 expected.states in
   let actual=P.evaluate ~check:(fun()->()) model reached formula in
   assert(B.count_exact (S.vars model) actual=string_of_int count);
   assert(S.token_bits_cached model 0)
 )["binary";"one-hot"];
 print_endline "Affine guards match the explicit explorer and defer reconstruction until token queries"

let () =
 (* A conserved total does not authorize exceeding a smaller explicit place
    limit. In particular the eliminated pivot may overflow on an enabled fire. *)
 let net={Petri.places=[|{id="pivot";initial=Z.one};{id="source";initial=Z.one};{id="other";initial=Z.zero}|];
  transitions=[|Petri.transition_of_arrays "into-pivot" [|Z.zero;Z.one;Z.zero|] [|Z.one;Z.zero;Z.zero|];
                Petri.transition_of_arrays "weighted" [|Z.zero;Z.of_int 3;Z.zero|] [|Z.zero;Z.zero;Z.of_int 3|];
                Petri.transition_of_arrays "weighted-pivot" [|Z.of_int 3;Z.zero;Z.zero|] [|Z.zero;Z.zero;Z.of_int 3|];
                Petri.transition_of_arrays "read-other" [|Z.zero;Z.zero;Z.one|] [|Z.zero;Z.zero;Z.one|]|];metadata=[]} in
 List.iter(fun encoding->List.iter(fun relation->
  let model=S.compile net {Config.defaults with bounds="uniform";bound=Z.one;encoding;relation;workers=1} in
  assert(List.mem_assoc 0 (Reduction.equations (Option.get (S.reduction model))));
  expect_status Bound_exceeded(fun()->S.explore model)
 ) ["local";"partitioned";"global"]) ["binary";"one-hot"];
 print_endline "Conserved pivot overflow is still rejected under a smaller explicit bound"

let () =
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

let () =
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
   let verify xml ~backward unreachable_expected=
     temp ("<property-set>"^xml^"</property-set>")(fun properties->
       let checked=run ~properties config in
       let verdicts=member "verdicts" checked in
       (* The certified backward COI can settle every property without
          constructing the complete forward reachable set. *)
       assert(member "reachability_complete" checked=`Bool false);
       assert(member "states" checked=`Null);
       if backward then
         assert(member "kind" (member "proof" checked)=`String "property-directed-backward-fixpoints");
       assert(member "exists-back" verdicts=`Bool true);
       assert(member "always-back" verdicts=`Bool false);
       Option.iter(fun expected->assert(member "unreachable" verdicts=`Bool expected))unreachable_expected) in
   verify witnessed ~backward:false None;
   verify (witnessed ^ property "unreachable" (exists "<false/>")) ~backward:true (Some false))

let () =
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
   assert(member "implementation" result=`String "table");
   assert(member "states" result=`String "3");
   assert(member "states" automatic=member "states" result);
   assert(member "strategy" (automatic |> member "auto_strategy" |> member "options")=`String "chaining");
   let bound_history=member "bound_history" automatic |> to_list in
   let selection=Solver.inspect_auto_strat ~bound_history model_path
     {Config.defaults with workers=1;timeout=5.} in
   assert(member "auto_strategy_history" selection=member "auto_strategy_history" automatic);
   match member "bound_history" result with
   | `List (retry::_)->assert(to_int(member "variables" retry)<=256)
   | _->assert false);
 print_endline "Adaptive bounds switch to Table when a retry crosses the native capacity"

let test_colored_slots () =
  let sort id body=Printf.sprintf "<namedsort id='%s'>%s</namedsort>" id body in
  let usersort id=Printf.sprintf "<usersort declaration='%s'/>" id in
  let finite values="<finiteenumeration>"^String.concat "" (List.map(fun id->
      Printf.sprintf "<feconstant id='%s'/>" id)values)^"</finiteenumeration>" in
  let variable id sort=Printf.sprintf "<variabledecl id='%s'>%s</variabledecl>" id (usersort sort) in
  let sub text="<subterm>"^text^"</subterm>" in
  let token value="<structure><numberof>"^sub "<numberconstant value='1'><positive/></numberconstant>"
                  ^sub value^"</numberof></structure>" in
  let bind id=Printf.sprintf "<variable refvariable='%s'/>" id in
  let packet="<tuple>"^sub(bind "a")^sub(bind "b")^"</tuple>" in
  let place id sort marking=Printf.sprintf "<place id='%s'><type><structure>%s</structure></type>%s</place>"
      id (usersort sort) marking in
  let arc id src dst value=Printf.sprintf
      "<arc id='%s' source='%s' target='%s'><hlinscription>%s</hlinscription></arc>" id src dst (token value) in
  let header residents="<pnml><net id='test' type='http://www.pnml.org/version-2009/grammar/symmetricnet'>"
    ^"<declaration><structure><declarations>"
    ^sort "A" (finite residents)^sort "B" (finite ["blue";"red";"green"])
    ^sort "AB" ("<productsort>"^usersort "A"^usersort "B"^"</productsort>")
    ^variable "a" "A"^variable "b" "B"^variable "c" "B"^variable "other" "A"
    ^"</declarations></structure></declaration><page id='page'>" in
  let body=place "start" "A" ("<hlinitialMarking>"^token("<all>"^usersort "A"^"</all>")^"</hlinitialMarking>")
    ^place "packet" "AB" ""^place "permit" "B" ""^place "done" "A" ""
    ^"<transition id='pick'/><transition id='finish'><condition><structure><equality>"
    ^sub(bind "b")^sub "<useroperator declaration='blue'/>"
    ^"</equality></structure></condition></transition>"
    ^arc "a1" "start" "pick" (bind "a")^arc "a2" "pick" "packet" packet
    ^arc "a3" "pick" "permit" (bind "c")^arc "a4" "packet" "finish" packet
    ^arc "a5" "permit" "finish" (bind "b")^arc "a6" "finish" "done" (bind "a") in
  let model ?(residents=["resident"]) extra=header residents^body^extra^"</page></net></pnml>" in
  let config={Config.defaults with auto_strat=true} in
  temp (model (place "unused" "B" "")) (fun model_path->
      let plan=Option.get(Colored_slots.compile ~check:ignore model_path) in
      let places=Array.of_list(List.mapi(fun i id->
        Petri.{id; initial=(if i=0 then Z.one else Z.zero)})
        ["start_resident";"packet_resident_blue";"packet_resident_red";
         "packet_resident_green";"permit_blue";"permit_red";"permit_green";
         "done_resident"]) in
      let picks=List.concat_map(fun packet->
        List.map(fun permit->
          Petri.Arcs.transition (Printf.sprintf "p%d%d" packet permit)
            [0,Z.one] [packet,Z.one;permit,Z.one]) [4;5;6]) [1;2;3] in
      let finish=Petri.Arcs.transition "f" [1,Z.one;4,Z.one] [7,Z.one] in
      let net=Petri.{places;transitions=Array.of_list(finish::picks);metadata=[]} in
      let check=ignore in
      let unfolding=Result.get_ok(Colored_slots.verify_unfolding ~check plan net) in
      let changed=Array.copy net.transitions in
      changed.(0)<-Petri.Arcs.transition "f" [1,Z.one;4,Z.of_int 2] [7,Z.one];
      assert(Result.is_error(Colored_slots.verify_unfolding ~check plan {net with transitions=changed}));
      let queries=Option.get(Colored_solve.unfolded_ctl_queries ~check plan unfolding
        Property.[{id="family";formula=Fireable(List.map(fun (t:Petri.transition)->t.id)picks)};
                  {id="binding";formula=EF(Fireable ["p14"])};
                  {id="finish";formula=EF(Fireable ["f"])}]) in
      let properties=List.map fst queries in
      let observations=List.concat_map snd queries in
      assert(List.length observations=1);
      let observed=Colored_slots.with_binding_observations plan observations in
      let quotient=Colored_slots.explore ~check ~memory:1_000_000_000
          ?symmetry:(Colored_slots.Symmetry.create observed)
          ~on_round:(fun _ _->()) observed in
      assert(Colored_solve.verdicts ~check ~properties observed quotient=
        ["family",`Bool true;"binding",`Bool true;"finish",`Bool true]));
  temp (model "") (fun model_path->
      let plan=Option.get(Colored_slots.compile ~check:ignore model_path) in
      let graph=Colored_slots.explore ~check:ignore ~memory:1_000_000_000
          ~on_round:(fun _ _->()) plan in
      let states_for name=Array.to_list graph.markings |> List.filter(fun m->
          Z.equal (Colored_slots.token_total plan m name) Z.one) in
      assert(Array.length graph.markings=11);
      assert(List.length(states_for 1)=9);
      assert(List.length(states_for 3)=1);
      let result=Solver.run model_path config in
      let selection=Solver.inspect_auto_strat model_path config in
      let open Yojson.Safe.Util in
      assert(member "states" result=`String "11");
      assert(member "deadlocks" result=`String "9");
      assert(member "auto_strategy_history" result=
             member "auto_strategy_history" selection);
      let open Property in
      let target=Le(Constant Z.one,Tokens ["done"]) in
      let properties=[{id="can_finish";formula=EF(Fireable ["finish"])};
                      {id="must_finish";formula=AF target};
                      {id="reachable";formula=EF target}] in
      let expected=["can_finish",`Bool true;"must_finish",`Bool false;"reachable",`Bool true] in
      assert(Colored_solve.verdicts ~check:ignore ~properties plan graph=expected);
      let symmetry=Option.get(Colored_slots.Symmetry.create plan) in
      let quotient=Colored_slots.explore ~check:ignore ~memory:1_000_000_000 ~symmetry
          ~on_round:(fun _ _->()) plan in
      assert(Array.length quotient.markings=7);
      assert(Colored_solve.verdicts ~check:ignore ~properties plan quotient=expected);
      let representatives=Colored_slots.States.create 7 in
      Array.iteri(fun i m->Colored_slots.States.add representatives m i)quotient.markings;
      let project m=Colored_slots.Symmetry.normalize ~check:ignore plan symmetry m
                    |> Colored_slots.States.find representatives in
      let projected=Array.map project graph.markings in
      Array.iteri(fun i _->
          let collect graph state =
            let edges=ref [] in
            Colored_slots.iter_edges graph state (fun event target->
                edges:=(event,target)::!edges);
            List.rev !edges in
          let expected=List.map(fun(event,j)->event,projected.(j))(collect graph i) in
          assert(List.sort_uniq Stdlib.compare expected =
                 List.sort_uniq Stdlib.compare (collect quotient projected.(i))))graph.markings;
      let properties_xml="<property-set><property><id>can_finish</id><formula><exists-path><finally>"
        ^"<is-fireable><transition>finish</transition></is-fireable></finally></exists-path></formula>"
        ^"</property></property-set>" in
      temp properties_xml (fun properties->
          let config={config with exam="ReachabilityFireability"} in
          let result=Solver.run ~properties model_path config in
          assert(member "states" result=`Null);
          assert(member "symmetry_states" result=`String "7");
          assert(member "can_finish" (member "verdicts" result)=`Bool true);
          let history=member "auto_strategy_history" (Solver.inspect_auto_strat model_path config) in
          assert(member "auto_strategy_history" result=history));
      let property id formula="<property><id>"^id^"</id><formula>"^formula^"</formula></property>" in
      let ef target="<exists-path><finally>"^target^"</finally></exists-path>" in
      let ag target="<all-paths><globally>"^target^"</globally></all-paths>" in
      let at_least place n="<integer-le><integer-constant>"^string_of_int n
        ^"</integer-constant><tokens-count><place>"^place^"</place></tokens-count></integer-le>" in
      let config={config with exam="ReachabilityCardinality"} in
      let run_cardinality body ~reason ~complete ~states ~expected =
        temp ("<property-set>"^body^"</property-set>") (fun properties->
            let result=Solver.run model_path ~properties config in
            assert(member "reachability_complete" result=`Bool complete);
            assert(member "symmetry_states" result=states);
            assert(member "verdicts" result=`Assoc expected);
            assert(result |> member "auto_strategy" |> member "reason" = `String reason);
            let history=member "auto_strategy_history" (Solver.inspect_auto_strat ~properties model_path config) in
            assert(member "auto_strategy_history" result=history)) in
      let witnessed=property "can_finish" (ef(at_least "done" 1)) ^
                    property "always_start" (ag(at_least "start" 1)) in
      let expected=["can_finish",`Bool true;"always_start",`Bool false] in
      let witnesses="parametric_colored_cardinality_witnesses" in
      run_cardinality witnessed ~reason:witnesses ~complete:false ~states:`Null ~expected;
      (* The nonlinear target still exercises exhaustion after linear proofs. *)
      let done_count="<tokens-count><place>done</place></tokens-count>" in
      let unreachable="<integer-le><integer-constant>2</integer-constant><integer-product>"
        ^done_count^done_count^"</integer-product></integer-le>" in
      run_cardinality
        (witnessed ^ property "unreachable" (ef unreachable) ^
         property "invariant" (ag(at_least "done" 0)))
        ~reason:witnesses ~complete:true ~states:(`String "7")
        ~expected:(expected @ ["unreachable",`Bool false;"invariant",`Bool true]);
      run_cardinality (witnessed ^ property "nested" (ef(ef(at_least "done" 1))))
        ~reason:"parametric_colored_symmetry" ~complete:true ~states:(`String "7")
        ~expected:(expected @ ["nested",`Bool true]));
  temp (model (arc "unsafe" "pick" "packet" packet)) (fun path->
      assert(Colored_slots.compile ~check:ignore path=None));

  let retire=place "retired" "A" ""^"<transition id='retire'/>"
    ^arc "retire_in" "done" "retire" (bind "a")
    ^arc "retire_out" "retire" "retired" (bind "a") in
  temp (model ~residents:["r1";"r2";"r3"] retire) (fun model_path->
      let plan=Option.get(Colored_slots.compile ~check:ignore model_path) in
      let open Property in
      let goal=Neg(Le(Tokens["retired"],Constant Z.one)) in
      let score=Colored_witness.scores ~check:ignore plan in
      let initial=Colored_slots.initial in
      assert(score goal initial=Some(Z.of_int 4,Z.of_int 2));
      assert(score (Or[False;goal]) initial=score goal initial);
      assert(score (And[False;goal]) initial=None);
      let file extra="<property-set><property><id>always-small</id><formula><all-paths><globally>"
        ^"<integer-le><tokens-count><place>retired</place></tokens-count><integer-constant>1</integer-constant></integer-le>"
        ^"</globally></all-paths></formula></property>"^extra^"</property-set>" in
      let config={config with exam="ReachabilityCardinality";timeout=10.} in
      let open Yojson.Safe.Util in
      temp (file "") (fun properties->
          let result=Solver.run ~properties model_path config in
          assert(member "verdicts" result=`Assoc["always-small",`Bool false]);
          assert(member "reachability_complete" result=`Bool false);
          let exploration=member "exploration" result in
          assert(member "rounds" exploration=`Int 0);
          let evidence=List.hd(to_list(member "witnesses" exploration)) in
          assert(member "id" evidence=`String "always-small");
          assert(member "method" evidence=`String "greedy");
          assert(to_int(member "depth" evidence)>=6));
      let impossible="<property><id>too-many</id><formula><exists-path><finally><integer-le>"
        ^"<integer-constant>10</integer-constant><integer-product>"
        ^"<tokens-count><place>retired</place></tokens-count><tokens-count><place>retired</place></tokens-count>"
        ^"</integer-product></integer-le></finally></exists-path></formula></property>" in
      temp (file impossible) (fun properties->
          let result=Solver.run ~properties model_path config in
          assert(member "reachability_complete" result=`Bool true);
          assert(member "verdicts" result=`Assoc["always-small",`Bool false;"too-many",`Bool false])));

  let blue_packet="<tuple>"^sub(bind "a")^sub "<useroperator declaration='blue'/>"^"</tuple>" in
  let guarded_loop name op =
    "<transition id='"^name^"'><condition><structure><"^op^">"^sub(bind "a")^sub(bind "other")
    ^"</"^op^"></structure></condition></transition>"
    ^arc (name^"_pre") "packet" name blue_packet^arc (name^"_post") name "packet" blue_packet in
  temp (model ~residents:["first";"second";"different";"fresh"]
          (guarded_loop "equal" "equality"^guarded_loop "unequal" "inequality")) (fun path->
      let open Colored_slots in
      let plan=Option.get(compile ~check:ignore path) in
      let names=Array.to_list(Array.map place_id (places plan)) |> index in
      let update_place name rank delta m=update plan m (Hashtbl.find names name) rank delta in
      (* Two blue packets are interchangeable. The red packet distinguishes
         its owner and the remaining resident is still in the initial place. *)
      let packet_place=(places plan).(Hashtbl.find names "packet") in
      let state=initial
        |> update_place "start" 0 (-1) |> update_place "start" 1 (-1) |> update_place "start" 2 (-1)
        |> update_place "packet" 0 1 |> update_place "packet" 1 1
        |> update_place "packet" (2+(place_strides packet_place).(1)) 1
        |> update_place "permit" 0 3 in
      let symmetry=Option.get(Symmetry.create plan) in
      let bindings=Symmetry.bindings plan symmetry state in
      assert(Symmetry.anchor_class_bindings bindings=[0,[0;1];1,[0;1]]);
      let count ?symmetry id =
        let event=Option.get(Array.find_opt(fun e->event_id e=id)(events plan)) in
        let count=ref 0 in
        each_successor ~check:ignore ?symmetry plan event state (fun _->incr count);
        !count in
      assert(count "finish"=2 && count ~symmetry:bindings "finish"=1);
      assert(count "equal"=2 && count ~symmetry:bindings "equal"=1);
      (* A second color can still come from the same class, another class or
         the fresh colors when the guard requires it to differ. *)
      assert(count "unequal"=6 && count ~symmetry:bindings "unequal"=3))

let () = test_colored_slots ()

let () =
  let source domain first second = Printf.sprintf {|
<pnml>
  <net id="n" type="http://www.pnml.org/version-2009/grammar/symmetricnet">
    <declaration><structure><declarations>
      <namedsort id="C">%s</namedsort>
      <namedsort id="P"><productsort><usersort declaration="C"/><usersort declaration="C"/></productsort></namedsort>
      <variabledecl id="x"><usersort declaration="C"/></variabledecl>
    </declarations></structure></declaration>
    <page id="page">
      <place id="source">
        <type><structure><usersort declaration="P"/></structure></type>
        <hlinitialMarking><structure><numberof><subterm><tuple>
          <subterm>%s</subterm><subterm>%s</subterm>
        </tuple></subterm></numberof></structure></hlinitialMarking>
      </place>
      <place id="target"><type><structure><usersort declaration="P"/></structure></type></place>
      <transition id="move"><condition><structure><equality>
        <subterm><tuple><subterm><variable refvariable="x"/></subterm><subterm>%s</subterm></tuple></subterm>
        <subterm><tuple><subterm>%s</subterm><subterm>%s</subterm></tuple></subterm>
      </equality></structure></condition></transition>
      <arc id="in" source="source" target="move"><hlinscription><structure><numberof><subterm><tuple>
        <subterm><variable refvariable="x"/></subterm><subterm>%s</subterm>
      </tuple></subterm></numberof></structure></hlinscription></arc>
      <arc id="out" source="move" target="target"><hlinscription><structure><tuple>
        <subterm><predecessor><subterm><variable refvariable="x"/></subterm></predecessor></subterm>
        <subterm>%s</subterm>
      </tuple></structure></hlinscription></arc>
    </page>
  </net>
</pnml>|} domain first second second first second second second in
  let check domain first second =
    temp (source domain first second) (fun path->
      let model=Colored_input.load ~check:ignore path in
      let open Colored_pnml in
      let initial=Simulation.initial model in
      let next=ref [] in
      Simulation.each_successor ~check:ignore model (Simulation.prepare model).(0) initial
        (fun marking->next:=marking.Simulation.bags::!next);
      assert(!next=[ [|Model.Int_map.empty; Model.Int_map.singleton 3 Z.one|] ]);
      temp "" (fun unfolded->
          Out_channel.with_open_bin unfolded (Unfold.write ~check:ignore ~max_bytes:65536 model);
          let net=Pnml.parse unfolded in
          assert(Array.length net.transitions=1);
          let graph=Explicit.explore ~bound:Z.one net in
          assert(Array.length graph.states=2))) in
  check {|<finiteenumeration><feconstant id="a"/><feconstant id="b"/></finiteenumeration>|}
    {|<useroperator declaration="a"/>|} {|<useroperator declaration="b"/>|};
  let range={|<finiteintrange start="8" end="9"/>|} in
  let literal value=
    Printf.sprintf {|<finiteintrangeconstant value="%d">%s</finiteintrangeconstant>|} value range in
  check range (literal 8) (literal 9)

let () =
  let open Colored_pnml in
  let open Model in
  let ranged name low high =
    {name; size=high-low+1; domain=Range(Z.of_int low,Z.of_int high)} in
  let large=ranged "large" (-4) 4091 and other=ranged "other" 97 4192 in
  let x={sort=large;value=Variable 0} and y={sort=other;value=Variable 1} in
  let constant n={sort=other;value=Constant(n-97)} in
  let guard=And [Compare(Eq,x,y); Compare(Le,constant 100,y); Compare(Lt,y,constant 102)] in
  let event={id="equal_in_window";inputs=[];outputs=[];guard;variables=[0;1]} in
  let model={places=[||];events=[|event|];variables=[|large;other|]} in
  let enumerate guard =
    let env=[|-1;-1|] and choices=ref [] and visits=ref 0 in
    let search=Bindings.prepare ~check:ignore model {event with guard} in
    Bindings.complete ~check:(fun()->incr visits) search env
      (fun env->choices:=(env.(0),env.(1))::!choices);
    assert(env=[|-1;-1|]);
    List.sort Stdlib.compare !choices,!visits in
  let choices,visits=enumerate guard in
  assert(choices=[104,3;105,4] && visits=4);
  let choices,_=enumerate (And [Compare(Eq,y,constant 100);
    Or [Compare(Eq,x,constant 100);Compare(Eq,x,constant 102)]]) in
  assert(choices=[104,3;106,3])

let () =
  let open Colored_pnml in
  let open Model in
  let bit = {name="bit";size=2;domain=Enumeration true} in
  let pair = {name="pair";size=4;domain=Product [|bit;bit|]} in
  let constant n = {sort=bit;value=Constant n} in
  let var n = {sort=bit;value=Variable n} in
  let tuple key value = {sort=pair;value=Tuple [|constant key;value|]} in
  let arc key value = {place=0;inscription=Number(Z.one,tuple key value)} in
  let x = var 0 and y = var 1 in
  let place = {id="state";sort=pair;initial=Int_map.of_list [0,Z.one;2,Z.one]} in
  let rotate = {id="rotate";inputs=[arc 0 x;arc 1 x];
    outputs=[arc 0 {sort=bit;value=Shift(x,1)};arc 1 x];guard=True;variables=[0]} in
  let copy = {id="copy";inputs=[arc 1 x;arc 0 y];outputs=[arc 1 y;arc 0 y];
    guard=Compare(Ne,x,y);variables=[0;1]} in
  let model = {places=[|place|];events=[|rotate;copy|];variables=[|bit;bit|]} in
  let check () = () in
  assert (Simulation.functional_coordinates ~check model = [0,0]);
  assert (conserves_place model 0);
  assert (Simulation.state_space ~check ~memory:(64*1024*1024) ~progress:ignore model = (4,0));
  assert (Simulation.functional_state_space ~check ~memory:(64*1024*1024)
    ~progress:ignore model [0,0] = (4,0));
  temp "" (fun path->
      Out_channel.with_open_bin path (Unfold.write ~check ~max_bytes:65536 model);
      let net = Pnml.parse path in
      let graph = Explicit.explore ~bound:Z.one net in
      let plans = Simulation.prepare model in
      assert (Array.length graph.states = 4);
      Array.iteri (fun index tokens->
          let initial = Array.fold_left (fun (rank,bag) weight->
              rank+1,add_token rank weight bag) (0,Int_map.empty) tokens |> snd in
          let marking = Simulation.initial {model with places=[|{place with initial}|]} in
          let colored_edges = ref [] in
          Array.iteri (fun event plan->
              Simulation.each_successor ~check model plan marking (fun next->
                  let tokens = Array.init pair.size (fun rank->
                      Option.value ~default:Z.zero (Int_map.find_opt rank next.bags.(0))) in
                  colored_edges := (event,tokens)::!colored_edges)) plans;
          let pt_edges = List.map (fun (id,target)->
              let separator = String.index id '_' in
              let event = int_of_string (String.sub id 1 (separator-1)) in
              event,graph.states.(target)) graph.edges.(index) in
          assert (List.sort Stdlib.compare pt_edges = List.sort Stdlib.compare !colored_edges)) graph.states);
  let table = {id="table";sort=bit;initial=Int_map.singleton 0 Z.one} in
  let read = {place=1;inscription=Number(Z.one,x)} in
  let with_reads event reads =
    {event with inputs=reads @ event.inputs;outputs=reads @ event.outputs} in
  let overdraw = with_reads {rotate with id="overdraw"} [read;read] in
  let model = {model with places=[|place;table|];events=[|with_reads rotate [read];copy;overdraw|]} in
  assert (constant_marking model 1);
  assert (Simulation.state_space ~check ~memory:(64*1024*1024) ~progress:ignore model = (3,1));
  temp "" (fun path->
      Out_channel.with_open_bin path (Unfold.write ~check ~max_bytes:65536 model);
      let net = Pnml.parse path in
      assert (Array.length net.places = 5);
      assert (Array.length net.transitions = 3);
      let graph = Explicit.explore ~bound:Z.one net in
      assert (Array.length graph.states = 3);
      let deadlocks = Array.fold_left (fun n edges->if edges=[] then n+1 else n) 0 graph.edges in
      assert (deadlocks = 1))

let () =
  let open Colored_pnml in
  let open Model in
  let check = ignore in
  let key = {name="station";size=3;domain=Enumeration false} in
  let value = {name="counter";size=64;domain=Range(Z.zero,Z.of_int 63)} in
  let pair = {name="station_counter";size=192;domain=Product [|key;value|]} in
  let station = {sort=key;value=Variable 0} in
  let tuple n = {sort=pair;value=Tuple [|station;{sort=value;value=Constant n}|]} in
  let arc place expression = {place;inscription=Number(Z.one,expression)} in
  let places = [|
    {id="active";sort=pair;initial=Int_map.singleton 71 (Z.of_int 2)};
    {id="paused";sort=pair;initial=Int_map.empty};
    {id="attempts";sort=key;initial=Int_map.empty}
  |] in
  let pause = {id="pause";inputs=[arc 0 (tuple 7)];outputs=[arc 1 (tuple 23)];
               guard=True;variables=[0]} in
  let count = {pause with id="pause_and_count";outputs=arc 2 station::pause.outputs} in
  let model = {places;events=[|pause;count|];variables=[|key|]} in
  let layout = Option.get (Packed.detect ~check model) in
  assert (layout.bits = 14 && layout.residual = [|2|]);
  let expected = (6,3) in
  assert (Packed.state_space ~check ~memory:(64*1024*1024) ~progress:ignore model layout = expected);
  assert (Simulation.state_space ~check ~memory:(64*1024*1024) ~progress:ignore model = expected);
  temp "" (fun path->
      Out_channel.with_open_bin path (Unfold.write ~check ~max_bytes:65536 model);
      let graph = Explicit.explore ~bound:(Z.of_int 2) (Pnml.parse path) in
      let deadlocks = Array.fold_left (fun n edges->if edges=[] then n+1 else n) 0 graph.edges in
      assert ((Array.length graph.states,deadlocks) = expected));
  let create = {pause with id="create";inputs=[];outputs=[arc 0 (tuple 7)]} in
  assert (Packed.detect ~check {model with events=[|pause;count;create|]} = None)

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

let () =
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
    assert(member "chosen_order" report=`String "symmetry");
    let nodes name =
      let sample=member name report in
      to_int(member "preparation_nodes" sample)+to_int(member "sample_reached_nodes" sample) in
    assert(nodes "candidate"<nodes "baseline");
    let operations name=report |> member name |> member "preparation_operations" |> to_int in
    assert(operations "candidate"<=operations "baseline");
    assert(member "auto_strategy_history" inspect=member "auto_strategy_history" auto));
  let ordered=Auto_strategy.select ~check:ignore (philosophers_population ~packed:true 4) config
    |> Auto_strategy.describe_selection in
  let open Yojson.Safe.Util in
  assert(ordered |> member "symmetry" |> member "order_reason" = `String "same_order");
  let quotient=Option.get(Population.build ~check:ignore net families) in
  let model=S.compile quotient.net config in
  let reached=S.explore model in
  let deadlocks=S.deadlocks model reached in
  let module Count=Population.Count(B) in
  let coordinate place n=S.token_value model place (Z.of_int n) in
  let count=Count.create ~check:ignore quotient ~coordinate
    ~count:(fun set->Z.of_string(B.count_exact (S.vars model) set)) in
  let explicit=Explicit.explore ~bound:Z.one net in
  assert(Z.equal (count reached) (Z.of_int(Array.length explicit.states)));
  assert(Z.equal (count deadlocks) (Z.of_int(Array.fold_left(fun n edges->
    if edges=[] then n+1 else n)0 explicit.edges)));
  let events,_=Option.get(S.witness model ~reached ~target:deadlocks) in
  let events,markings=Population.lift ~check:ignore quotient events in
  let final=List.fold_left(fun marking id->Petri.fire(Petri.transition net id)marking)(Petri.initial net)events in
  assert(final=List.hd(List.rev markings) && Petri.successors net final=[]);
  print_endline "Exact incidence symmetry, partial groups, property observations and population lifting passed"

let independent_population n =
  let places=Array.init (2*n)(fun i->
    symmetry_place ((if i<n then "start" else "done")^string_of_int(i mod n)) (if i<n then 1 else 0)) in
  let transitions=Array.init n(fun i->symmetry_transition ("finish"^string_of_int i) [i] [i+n]) in
  {Petri.places;transitions;metadata=[]}

let () =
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

let () =
  let config={Config.defaults with auto_strat=true;workers=1;diagnostics=true} in
  let open Yojson.Safe.Util in
  let describe net config=Auto_strategy.select ~check:ignore net config |> Auto_strategy.describe_selection in
  let limit=Config.variable_capacity Config.C68mt in
  let at=describe (independent_population limit) config |> member "symmetry" in
  assert(member "variables_before" at=`Int limit && member "variables_after" at=`Int limit);
  assert(member "aggregation_reason" at=`String "within_native_capacity");
  let net=independent_population (limit+1) in
  let unsupported=describe net {config with exam="UpperBounds"} |> member "symmetry" in
  assert(member "aggregation_reason" unsupported=`String "unsupported_exam");
  assert(member "variables_before" unsupported=member "variables_after" unsupported);
  with_symmetry_pnml net (fun path->
    List.iter(fun exam->
      let result=Solver.run_pt path {config with exam} in
      let choice=member "auto_strategy" result in
      let report=member "symmetry" choice in
      assert(member "aggregation_reason" report=`String "applied");
      assert(to_int(member "variables_before" report)=limit+1);
      assert(to_int(member "variables" result)<limit);
      assert(member "implementation" result=`String "c68mt");
      assert(member "states" result=`String(Z.to_string(Z.shift_left Z.one (limit+1))));
      assert(member "deadlocks" result=`String "1");
      if exam="OneSafe" then assert(result |> member "verdicts" |> member "OneSafe" = `Bool true)
    )["StateSpace";"OneSafe"]);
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
  print_endline "Population threshold, exact large counts, OneSafe and original deadlock traces passed"

let () =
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
        assert(member "auto_strategy_history" automatic=member "auto_strategy_history" inspection)
      )["Liveness";"QuasiLiveness"]
    )
  )[net,true;blocked,false];
  assert(match Auto_strategy.select ~check ~generic_formula:Property.False net
    {base with auto_strat=true;exam="Liveness"} with
    | Auto_strategy.Marked_graph _->false
    | _->true);
  print_endline "Marked graph liveness certificates agree with symbolic verdicts"
