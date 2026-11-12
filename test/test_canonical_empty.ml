(* Every queen attacks all three other corners. KQvKQ has no legal state,
   while KPvKQ has white-to-move states. The empty promotion dependency must
   not fail the inclusion check between the two symmetry groups. *)
module E=Chess.Endgames
module M=Chess.Material_endgames
module C=struct let max_pieces=4 let squares=[2,2;5,2;2,5;5,5] end
module V=M.Variables_with_copies(C)(struct let copies=3 let order=M.Interleaved end)
module B=Robdds.C68.Make(V)
module Base=M.Make_with_options(B)(C)(struct let copies=3 let strategy=Robdds.Quotient.Uncanonicalized end)
module Check(O:sig val strategy:Robdds.Quotient.strategy end)=struct
  module G=M.Make_with_options(B)(C)(struct let copies=3 let strategy=O.strategy end)
  let run ()=
    let material=M.normalize [E.White,E.King;E.Black,E.King;E.White,E.Pawn;E.Black,E.Queen] in
    let a=Base.solve material and b=G.solve material in
    List.iter(fun color->
      let a=Base.values a color and b=G.values b color in
      List.iter(fun(x,y)->assert(B.equals x y))
        [a.valid,b.valid;a.mate,b.mate;a.win,b.win;a.lose,b.lose;a.draw,b.draw]
    ) [E.White;E.Black];
    let empty=M.normalize[E.White,E.King;E.Black,E.King;E.White,E.Queen;E.Black,E.Queen] in
    let table=Option.get(G.lookup empty) in
    assert(B.equals (G.values table E.White).valid B.f && B.equals (G.values table E.Black).valid B.f)
end
module T=Check(struct let strategy=Robdds.Quotient.Transition end)
module P=Check(struct let strategy=Robdds.Quotient.Project end)
module F=Check(struct let strategy=Robdds.Quotient.Filter end)
let ()=T.run ();P.run ();F.run ()
