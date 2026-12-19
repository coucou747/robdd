open Lib_mcc
open Mcc_test_common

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
let case_1 () =
 let net=Pnml.parse "../data_mcc/fixtures/cycle.pnml" in
 List.iter(fun net->
 let graph=Explicit.explore ~bound:Z.one net in
 let model=S.Compile.compile net {Config.defaults with workers=1} in let reached=S.Explore.explore model in
 let open Property in
 let a=Le(Tokens["p"],Constant Z.zero) in
 let formulas=[EX a;AX a;EF a;AF a;EG a;AG a;EU(True,a);AU(True,a);AG(EF a);AF(AG a);EG(AF a);Neg(EX True);AX True;AG True;EU(a,Deadlock);AU(a,Deadlock)] in
 List.iter(fun formula->
  let truth=explicit_ctl net graph formula in
  let expected=Array.to_list(Array.mapi(fun i yes->if yes then S.Model.marking model graph.states.(i) else B.f)truth) |> S.Arithmetic.any in
  assert(B.equals expected (P.evaluate ~check:(fun()->()) model reached formula));
  assert(P.holds_initial ~check:(fun()->()) model reached formula=truth.(0));
  assert(P.holds_initial_from_domain ~check:(fun()->()) model formula=truth.(0))
 )formulas
 ) [net;{net with transitions=Array.sub net.transitions 0 1};{net with transitions=[||]}];
 print_endline "CTL fixed points agree with the independent explicit evaluator"

let case_2 () =
 let initial=Z.shift_left Z.one 80 in
 let net={Petri.places=[|{id="large";initial}|];transitions=[||];metadata=[]} in
 let model=S.Compile.compile net {Config.defaults with workers=1;bound=initial} in
 let reached=S.Explore.explore model in
 List.iter(fun n->List.iter(fun formula->
   let expected=if Property.atom net (Petri.initial net) formula then reached else B.f in
   assert(B.equals expected(P.evaluate ~check:(fun()->())model reached formula)))
   [Property.Le(Property.Tokens["large"],Property.Constant n);Property.Le(Property.Constant n,Property.Tokens["large"])])
 [Z.pred initial;initial;Z.succ initial];
 print_endline "Aggregated symbolic predicates preserve exact large integers"

let case_3 () =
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
   let model=S.Compile.compile net {Config.defaults with encoding;workers=1} in
   let groups=(Reduction.groups (Option.get (S.Model.reduction model))) in
   assert(Array.exists(fun (g:Reduction.group)->g.kind=Exclusive && g.exact)groups);
   assert(Array.exists(fun (g:Reduction.group)->g.kind=Exclusive && not g.exact)groups);
   let reached=S.Explore.explore model in
   List.iter(fun formula->
     let expected=Array.to_list graph.states |> List.filter_map(fun marking->
       if atom net marking formula then Some(S.Model.marking model marking) else None) |> S.Arithmetic.any in
     assert(B.equals expected (P.evaluate ~check:ignore model reached formula))
   )formulas;
   let expected=List.map(fun (id,places)->
     id,Array.fold_left(fun maximum marking->
       Z.max maximum (eval_integer net marking (Tokens places)))Z.zero graph.states
   )bounds in
   assert(P.upper_bounds ~check:ignore model reached bounds=expected)
 )["binary";"one-hot"];
 print_endline "Token counts use certified exclusive groups and preserve signed comparisons"


let run () =
  case_1 ();
  case_2 ();
  case_3 ()
