open Lib_mcc
module B=Robdds.C68MT.Make(struct let workers=1 let segments=64 end)(Symbolic.V)
module S=Symbolic.Make(B)
module P=Property.Make(B)
let expect_status status f=try ignore(f());failwith "expected failure" with Status.Error(s,_) when s=status->()
let temp text f=let p=Filename.temp_file "mcc-test" ".xml" in
 Fun.protect ~finally:(fun()->Sys.remove p) (fun()->let ch=open_out p in output_string ch text;close_out ch;f p)
let wrap body="<pnml xmlns='http://www.pnml.org/version-2009/grammar/pnml'><net id='n' type='http://www.pnml.org/version-2009/grammar/ptnet'><page id='page'>"^body^"</page></net></pnml>"
let compare ?(encodings=["binary";"one-hot"]) net bound =
 let graph=Explicit.explore ~bound net in
 List.iter(fun encoding->List.iter(fun relation->List.iter(fun strategy->
  if relation<>"global" || strategy<>"saturation" then begin
  let config={Config.defaults with bound;encoding;strategy;relation;workers=1} in
  let model=S.compile net config in
  let reached=S.explore model in
  if B.count_exact model.vars reached<>string_of_int(Array.length graph.states) then failwith(Printf.sprintf "%s %s: got %s expected %d" encoding strategy (B.count_exact model.vars reached) (Array.length graph.states));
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
    assert(B.equals (B.(&&&) reached (S.pre model state)) pred)) graph.states
 end) ["bfs-frontier";"bfs-reached";"saturation"]) ["local";"partitioned";"global"]) encodings
let () =
 let net=Pnml.parse "../data_mcc/fixtures/cycle.pnml" in compare net Z.one;
 let body="<place id='a'><initialMarking><text>1</text></initialMarking></place><place id='b'/><place id='c'/><place id='d'/><transition id='ab'/><transition id='bc'/><transition id='cd'/><transition id='da'/><transition id='sink'/><arc id='a1' source='a' target='ab'/><arc id='a2' source='ab' target='b'/><arc id='a3' source='b' target='bc'/><arc id='a4' source='bc' target='c'/><arc id='a5' source='c' target='cd'/><arc id='a6' source='cd' target='d'/><arc id='a7' source='d' target='da'/><arc id='a8' source='da' target='a'/><arc id='a9' source='a' target='sink'/><toolspecific tool='nupn' version='1.1'><structure units='1' root='u' safe='true'><unit id='u'><places>a b c d</places><subunits/></unit></structure></toolspecific>" in
 temp (wrap body)(fun path->let net=Pnml.parse path in compare ~encodings:["binary";"one-hot";"nupn"] net Z.one;
   List.iter(fun order->let model=S.compile net {Config.defaults with workers=1;encoding="nupn";order} in assert(B.count_exact model.vars (S.explore model)="5"))["pnml";"interaction";"nupn";"leaf-6";"hybrid"]);

 temp (wrap "<place id='p'><initialMarking><text>123456789012345678901234567890</text></initialMarking></place><transition id='t'/><arc id='a' source='p' target='t'><inscription><text>2</text></inscription></arc><arc id='b' source='p' target='t'/>") (fun p->
  let n=Pnml.parse p in assert(Z.equal n.transitions.(0).pre.(0) (Z.of_int 3));assert(Z.numbits n.places.(0).initial>64));
 temp (wrap "<place id='p'/><place id='p'/>") (fun p->expect_status Invalid_input (fun()->Pnml.parse p));
 temp (wrap "<place id='p'/><transition id='t'/><arc id='a' source='missing' target='t'/>") (fun p->expect_status Invalid_input(fun()->Pnml.parse p));
 temp (wrap "<referencePlace id='r' ref='p'/>") (fun p->expect_status Invalid_input(fun()->Pnml.parse p));
 temp (wrap "<place id='p'/><transition id='t'/><arc id='a' source='t' target='p'/>") (fun p->
  let n=Pnml.parse p in
  expect_status Bound_exceeded(fun()->Explicit.explore ~bound:Z.one n);
  let m=S.compile n {Config.defaults with workers=1} in expect_status Bound_exceeded(fun()->S.explore m));
 (* Source, sink, loop and empty transitions, with weighted conserved tokens. *)
 let places=Array.init 3(fun i->({Petri.id="p"^string_of_int i;initial=if i=0 then Z.of_int 3 else Z.zero}:Petri.place)) in
 let mk id pre post=({Petri.id;pre=Array.map Z.of_int pre;post=Array.map Z.of_int post}:Petri.transition) in
 let n={Petri.places;transitions=[|mk "a" [|2;0;0|] [|0;1;1|];mk "b" [|0;1;1|] [|2;0;0|];mk "noop" [|0;0;0|] [|0;0;0|]|];metadata=[]} in compare n (Z.of_int 3);
 (* Deterministic random conservative nets; both encodings are compared as sets. *)
 let rng=Random.State.make [|2026|] in
 for _=1 to 30 do
  let places=Array.init 4(fun i->({Petri.id="p"^string_of_int i;initial=if i=0 then Z.of_int 2 else Z.zero}:Petri.place)) in
  let transitions=Array.init 5(fun i->let a=Random.State.int rng 4 and b=Random.State.int rng 4 in
   let pre=Array.make 4 Z.zero and post=Array.make 4 Z.zero in pre.(a)<-Z.one;post.(b)<-Z.one;
   ({Petri.id="t"^string_of_int i;pre;post}:Petri.transition)) in
  compare {Petri.places;transitions;metadata=[]} (Z.of_int 2)
 done;
 let oversized={net with places=Array.init 129(fun i->({Petri.id=string_of_int i;initial=Z.zero}:Petri.place));transitions=[||]} in
 expect_status Unsupported(fun()->S.compile oversized Config.defaults);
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
  assert(B.equals expected (P.evaluate ~check:(fun()->()) model reached formula)))formulas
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
