module E=Chess.Endgames
module M=Chess.Material_endgames
module C=struct let max_pieces=4 let squares=List.init 12(fun i->2+i mod 4,4+i/4) end
module V=M.Variables_with_copies(C)(struct let copies=3 let order=M.Interleaved end)
module B=Robdds.C68.Make(V)
module Q=Robdds.Quotient.Make(B)
module Check(O:sig val strategy:Robdds.Quotient.strategy end)=struct
  module G=M.Make_with_options(B)(C)(struct let copies=3 let strategy=O.strategy end)
  let point p=
    let module S=(val G.space p.M.material:G.Assignment) in
    B.conj(List.map(fun v->B.assertvar v(S.assignment p v))(S.variables E.Current))
  let run ()=
    let start=M.position ~white_king:34 ~black_king:53 ~en_passant:4
      ~pieces:[E.White,E.Pawn,35;E.Black,E.Pawn,36] ~turn:E.White () in
    let dest=M.position ~white_king:34 ~black_king:53
      ~pieces:[E.White,E.Pawn,44] ~turn:E.Black () in
    assert(G.is_valid start && G.is_valid dest);
    assert(List.mem dest (G.successors start));
    let _,source=G.context start.material and _,target=G.context dest.material in
    let canonical=Q.canonicalize target (Q.rename (Q.variables target) 0 1 (point dest)) in
    let physical=Q.expand target canonical in
    let expected=(G.transition start.material dest.material).before E.White physical in
    let actual=Q.expand source (G.canonical_before start.material dest.material E.White canonical) in
    assert(B.equals expected actual);
    let module S=(val G.space start.material:G.Assignment) in
    assert(B.fetch(S.assignment start) actual)
end
module T=Check(struct let strategy=Robdds.Quotient.Transition end)
module P=Check(struct let strategy=Robdds.Quotient.Project end)
module F=Check(struct let strategy=Robdds.Quotient.Filter end)
let ()=T.run ();P.run ();F.run ()
