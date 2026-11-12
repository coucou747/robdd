module M=Chess.Material_endgames
module E=Chess.Endgames
module C=struct let max_pieces=3 let squares=List.init 16 (fun i->2+i mod 4,2+i/4) end
module Layout=struct let copies=3 let order=M.Interleaved end
module V=M.Variables_with_copies(C)(Layout)
module B=Robdds.C68.Make(V)
module Base=M.Make_with_options(B)(C)(struct let copies=3 let strategy=Robdds.Quotient.Uncanonicalized end)
module Check(O:sig val strategy:Robdds.Quotient.strategy end)=struct
  module G=M.Make_with_options(B)(C)(struct let copies=3 let strategy=O.strategy end)
  let run ()=
    List.iter (fun material->
      let expected=Base.solve material and actual=G.solve material in
      List.iter (fun side->
        let a=Base.values expected side and b=G.values actual side in
        List.iter (fun (x,y)->assert(B.equals x y))
          [a.valid,(G.Solver.values actual.report side).valid;a.valid,b.valid;a.win,b.win;a.lose,b.lose;a.draw,b.draw;a.mate,b.mate;a.stalemate,b.stalemate]
      ) [E.White;E.Black]
    ) [M.material (); M.material ~rooks:1 (); M.material ~pawns:1 ()]
end
module T=Check(struct let strategy=Robdds.Quotient.Transition end)
module P=Check(struct let strategy=Robdds.Quotient.Project end)
module F=Check(struct let strategy=Robdds.Quotient.Filter end)
let ()=T.run ();P.run ();F.run ()
