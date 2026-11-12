module Q=Robdds.Quotient
module C=struct let width=2 let height=2 end
module V=Connect4.Case.Indexed_with_copies(C)(struct let copies=3 end)
module B=Robdds.C68.Make(V)
module Base=Connect4.Solver.Make_with_options(B)(struct let strategy=Q.Uncanonicalized let copies=3 end)
module P4(O:sig val strategy:Q.strategy end)=struct
  module S=Connect4.Solver.Make_with_options(B)(struct let strategy=O.strategy let copies=3 end)
  let run ()=List.iter (fun gravity->
    let _,vars,ls,(w,l,d)=Base.won gravity 2 2 2 in
    let _,_,actual,(a,b,c)=S.won gravity 2 2 2 in
    List.iter (fun (x,y)->assert(B.equals x y)) [w,a;l,b;d,c];
    List.iter2 (fun (_,s,w,l,d) (_,a,b,c,e)->
      List.iter (fun (x,y)->assert(B.equals x y)) [s,a;w,b;l,c;d,e]) ls actual;
    assert(B.count vars w>0)
  ) [false;true]
end
module T=P4(struct let strategy=Q.Transition end)
module P=P4(struct let strategy=Q.Project end)
module F=P4(struct let strategy=Q.Filter end)
module K=Chess.King_rook_symbolic
module KV=K.Var_with_copies(struct let copies=3 end)
module KB=Robdds.C68.Make(KV)
module KR(O:sig val strategy:Q.strategy end)=struct
  module S=K.Make_with_options(KB)(struct let strategy=O.strategy let copies=3 end)
  let run ()=
    let table=S.build () in
    let counts=S.counts table in
    assert(counts.white.winning=175168 && counts.white.drawn=3612);
    assert(counts.black.winning=201700 && counts.black.drawn=25856);
    let p=Chess.King_rook.{white_king=50;black_king=56;rook=Some 1;turn=White} in
    assert(S.outcome table p=Chess.King_rook.Mate_in 1);
    assert(S.best_moves table p<>[])
end
module RT=KR(struct let strategy=Q.Transition end)
module RP=KR(struct let strategy=Q.Project end)
module RF=KR(struct let strategy=Q.Filter end)
let ()=
  assert(Connect4.Case.default_copies=Q.copies Connect4.Canonical.default_strategy);
  T.run ();P.run ();F.run ();
  if Array.mem "--full" Sys.argv then (RT.run ();RP.run ();RF.run ())
