module E=Chess.Endgames
module M=Chess.Material_endgames
module R=Chess.Endgame_rules
open E
module V=struct type t=int let compare a b=compare b a let equal=(=)
 let index x=x let pp=Format.pp_print_int end
module B=Robdds.C68.Make(V)
module S=struct
 type bdd=B.t type var=int
 let variables=function Current->[0;1;2;3;4;5] | Next->[6;7;8;9;10;11]
 let squares=List.init 64(fun s->s mod 8,s/8)
 let pieces=[White,King,(4,0);Black,King,(4,7);White,Queen,(3,0);Black,Queen,(3,7);
  White,Rook,(0,0);White,Rook,(7,0);Black,Rook,(0,7);Black,Rook,(7,7);
  White,Bishop,(2,0);Black,Bishop,(2,7);White,Knight,(1,0);Black,Knight,(1,7);
  White,Pawn,(4,1);Black,Pawn,(4,6)]
 let at board c p sq=if List.mem(c,p,sq)pieces then
   if p=Queen then B.asserttrue(if board=Current then 0 else 6) else B.t else B.f
 let occupied board sq=List.fold_left B.(|||) B.f(List.map(fun(c,p,_)->at board c p sq)pieces)
 let valid _ _=B.t
 let castle_right c side=B.asserttrue(match c,side with White,King_side->1|White,Queen_side->2|Black,King_side->3|Black,Queen_side->4)
 let en_passant_right c sq=if sq=(4,(if c=White then 5 else 2))then B.asserttrue 5 else B.f
end
module F=E.Fen(B)(S)
let ()=
 assert(F.of_bdd ~turn:White B.f=None);
 let all=B.conj(List.map B.asserttrue(S.variables Current)) in
 assert(F.of_bdd ~turn:White all=Some "rnbqk2r/4p3/8/8/8/8/4P3/RNBQK2R w KQkq e6 0 1");
 assert(F.of_bdd ~turn:Black all=Some "rnbqk2r/4p3/8/8/8/8/4P3/RNBQK2R b KQkq e3 0 1");
 assert(F.of_bdd ~turn:White B.t=Some "rnb1k2r/4p3/8/8/8/8/4P3/RNB1K2R w - - 0 1");
 List.iter(fun relation->assert(try ignore(F.of_bdd ~turn:White relation);false with Invalid_argument _->true))
  [B.asserttrue 6;B.equal_var 0 6;B.equal_var 0 12]

module C=struct let max_pieces=3 let squares=List.init 64(fun s->s mod 8,s/8) end
module O=struct let strategy=Robdds.Quotient.Uncanonicalized let copies=2 let order=M.Interleaved end
module W=M.Variables_with_copies(C)(O)
module D=Robdds.C68.Make(W)
module Check=R.Make(D)(C)(O)
let rule id=List.find(fun r->r.R.id=id)R.registry
let position turn=M.position ~white_king:36 ~black_king:52 ~pieces:[White,Pawn,28] ~turn ()
let ()=
 (* Geometry and colour reflection use exactly the same placements for both turns. *)
 let module A=(val Check.G.space(R.pawn White):Check.G.Assignment)in
 let fake=Check.G.solve(M.material ~bishops:1 ()) in
 let table=Check.G.solve(M.material ()) in
 ignore fake;ignore table;
 let module F=E.Fen(D)(A)in
 List.iter(fun turn->let p=position turn in
  let singleton=Check.cube(A.variables Current)(A.assignment p)in
  assert(F.of_bdd ~turn singleton=Some(Printf.sprintf "8/4k3/8/4K3/4P3/8/8/8 %s - - 0 1"(if turn=White then "w" else "b"))))[White;Black];
 let illegal=M.position ~white_king:0 ~black_king:1 ~pieces:[White,Pawn,8]~turn:White()in
 assert(F.of_bdd ~turn:White(Check.cube(A.variables Current)(A.assignment illegal))=None);
 let minor=Check.G.solve(M.material ~bishops:1 ()) in
 let result=Check.run(rule "MIN-01")minor White White in
 assert(result.status=R.Valid && result.domain>0);
 (* Empty domains are never a proof. *)
 let empty=Check.run(rule "DTM-01")(Check.G.solve ~distances:true(M.material()))White White in
 assert(empty.status=R.Empty);
 print_endline "FEN and rule engine tests passed"

module Small=struct
 let max_pieces=3
 let squares=List.concat_map(fun y->[0,y;7,y])(List.init 8 Fun.id)
end
module SV=M.Variables_with_copies(Small)(O)
module SB=Robdds.C68.Make(SV)
module SC=R.Make(SB)(Small)(O)
let ()=
 let roots=M.closure[R.pawn White;R.pawn Black] in
 List.iter(fun m->ignore(SC.G.solve ~distances:true m))roots;
 let captures=ref 0 and promotions=ref 0 and checks=ref 0 in
 List.iter(fun m->let table=SC.lookup m in
  let module A=(val table.SC.G.states:SC.G.Assignment) in
  List.iter(fun turn->
   let has_draw=SC.pre table turn(fun d->(SC.G.values d (R.other turn)).draw) in
   let has_not_draw=SC.pre table turn(fun d->let v=SC.G.values d (R.other turn)in SB.(v.valid &&& not' v.draw)) in
   SB.iter(fun bits->let position=A.decode turn bits in
    let successors=SC.G.successors position in
    List.iter(fun p->let mv=M.move position p in
     if mv.capture<>None then incr captures;
     if mv.promotion<>None then incr promotions)successors;
    let draw p=SC.G.outcome(SC.lookup p.M.material)p=M.Draw in
    assert(SB.fetch(A.assignment position)has_draw=List.exists draw successors);
    assert(not(SB.fetch(A.assignment position)has_not_draw)=List.for_all draw successors);
    incr checks)(A.variables Current)(A.valid Current turn);
   List.iter(fun id->let r=SC.run(rule id)table (if id="DTM-02"then R.other turn else turn)turn in
    assert(r.status=R.Valid || r.status=R.Empty))["WDL-01";"WDL-02";"DTM-01";"DTM-02"]
  )R.colors)roots;
 assert(!checks>0 && !captures>0 && !promotions>0);
 Printf.printf "Quantifiers checked on %d states, %d captures and %d promotions\n" !checks !captures !promotions

let ()=
 (* The initial double step escapes interception at a3; defender to move catches. *)
 let race=R.pursuit 0 in
 assert(race 8 10 true);
 assert(not(race 8 10 false));
 assert(not(race 16 10 false));
 assert(not(R.pursuit 24 8 63 true));
 (* b8=Q would stalemate Kh1 with Kf2; b8=R leaves a legal reply. *)
 assert(R.pursuit 13 49 7 true)

let parse_fen fen=
 let fields=String.split_on_char ' ' fen in
 match fields with
 | [placement;turn;"-";"-";"0";"1"]->
  let entries=ref [] in
  List.iteri(fun row line->let x=ref 0 in String.iter(fun ch->
   if ch>='1' && ch<='8' then x:= !x+Char.code ch-Char.code '0' else begin
    let color=if ch=Char.uppercase_ascii ch then White else Black in
    let piece=match Char.lowercase_ascii ch with 'k'->King|'q'->Queen|'r'->Rook|'b'->Bishop|'n'->Knight|'p'->Pawn|_->assert false in
    entries:=(color,piece,(7-row)*8+ !x):: !entries;incr x end)line;assert(!x=8))
    (String.split_on_char '/' placement);
  let king c=let _,_,s=List.find(fun(d,p,_)->c=d && p=King)!entries in s in
  M.position ~white_king:(king White)~black_king:(king Black)
   ~pieces:(List.filter(fun(_,p,_)->p<>King)!entries)~turn:(if turn="w"then White else Black)()
 | _->assert false
let ()=
 let pawn=SC.lookup(R.pawn White) in
 let module A=(val pawn.SC.G.states:SC.G.Assignment) in
 List.iter(fun turn->
  let r=SC.run(rule "KPK-10")pawn White turn in
  assert(r.status=R.Counterexample);
  let w=Option.get r.witness in let p=parse_fen w.source in
  assert(SC.G.is_valid p);
  assert(SC.G.outcome pawn p<> (if turn=White then M.Win else M.Lose));
  assert(SB.fetch(A.assignment p)(SC.geometric(rule "KPK-10")pawn White turn));
  List.iter(fun m->let target=SC.lookup m in
   let relation=(SC.G.transition pawn.material m).relation turn in
   match SC.move_witness pawn target turn relation false with None->()|Some w->
    let p=parse_fen w.source and q=parse_fen(Option.get w.destination)in
    let module D=(val target.SC.G.states:SC.G.Assignment)in
    assert(SC.G.is_valid p && SC.G.is_valid q);
    assert(List.mem q(SC.G.successors p));
    assert(SB.fetch(fun(bit,copy)->if copy=0 then A.assignment p(bit,0)else D.assignment q(bit,0))relation)
  )(SC.targets pawn.material))R.colors
