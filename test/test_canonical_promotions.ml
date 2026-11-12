(* A file-mirror-closed strip with promotion squares. This exercises material
   changes while keeping exhaustive BDD/distance comparisons inexpensive. *)
module E=Chess.Endgames
module M=Chess.Material_endgames
module C=struct let max_pieces=4 let squares=List.init 8(fun i->2+i mod 4,6+i/4) end
module V=M.Variables_with_copies(C)(struct let copies=3 let order=M.Interleaved end)
module B=Robdds.C68.Make(V)
module Base=M.Make_with_options(B)(C)(struct let copies=3 let strategy=Robdds.Quotient.Uncanonicalized end)
module Check(O:sig val strategy:Robdds.Quotient.strategy end)=struct
  module G=M.Make_with_options(B)(C)(struct let copies=3 let strategy=O.strategy end)
  let run ()=
    List.iter(fun material->
    let reference=Base.solve ~distances:true material and actual=G.solve ~distances:true material in
    List.iter(fun color->
      let a=Base.values reference color and b=G.values actual color in
      List.iter(fun(x,y)->assert(B.equals x y))
        [a.valid,b.valid;a.mate,b.mate;a.stalemate,b.stalemate;a.win,b.win;a.lose,b.lose;a.draw,b.draw];
      for ply=0 to 12 do
        let a=Base.at_most reference color ply and b=G.at_most actual color ply in
        assert(B.equals a.winning b.winning && B.equals a.losing b.losing)
      done
    ) [E.White;E.Black]
    ) [M.material ~pawns:1 ();M.material ~rooks:2 ()]
end
module T=Check(struct let strategy=Robdds.Quotient.Transition end)
module P=Check(struct let strategy=Robdds.Quotient.Project end)
module F=Check(struct let strategy=Robdds.Quotient.Filter end)
let ()=T.run ();P.run ();F.run ()
