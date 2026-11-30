module E=Chess.Endgames
module M=Chess.Material_endgames
module C=struct let max_pieces=4 let squares=List.init 16(fun s->2+s mod 4,2+s/4) end
module Check(O:sig val order:M.variable_order end)=struct
  module V=M.Variables_with_copies(C)(struct let copies=3 let order=O.order end)
  module B=Robdds.C68.Make(V)
  module G=M.Make_with_options(B)(C)(struct let copies=3 let strategy=Robdds.Quotient.Filter end)
  module Q=Robdds.Quotient.Make(B)
  let point (p:M.position) =
    let module S=(val G.space p.material:G.Assignment) in
    B.conj(List.map(fun v->B.assertvar v (S.assignment p v))(S.variables E.Current))
  let reflect p g=
    let entries=List.map2(fun (c,k) sq->c,k,Chess.Symetries.apply g (sq mod 8,sq/8)) p.M.material p.placement in
    let find color=let _,_,(x,y)=List.find(fun(c,k,_)->c=color && k=E.King) entries in x+8*y in
    let pieces=List.filter_map(fun(c,k,(x,y))->if k=E.King then None else Some(c,k,x+8*y)) entries in
    let en_passant=Option.map(fun file->let x,_=Chess.Symetries.apply g (file,5) in x) p.en_passant in
    M.position ?en_passant ~white_king:(find E.White) ~black_king:(find E.Black) ~pieces ~turn:p.turn ()
  let canonical_flag p=
    let _,c=G.context p.M.material in
    let module S=(val G.space p.material:G.Assignment) in
    B.fetch(S.assignment p)(Q.is_canonical c 0)
  let run ()=
    let p=M.position ~white_king:18 ~black_king:45 ~pieces:[E.White,E.Rook,27] ~turn:E.White () in
    let group,c=G.context p.material in
    assert(List.length group=8);
    let orbit=List.map(reflect p) group in
    (* All three pieces on a diagonal: stabilizer of size two. *)
    assert(List.length(List.sort_uniq compare orbit)=4);
    let canonical=List.filter canonical_flag orbit |> List.sort_uniq compare in
    assert(List.length canonical=1);
    let representative=List.hd canonical in
    let raw=Q.rename (Q.variables c) 0 1 (point p) in
    assert(B.equals(Q.canonicalize c raw)(point representative));
    assert(B.count(Q.variables c 0)(Q.expand c (point representative))=4);
    orbit

end
module A=Check(struct let order=M.Interleaved end)
module B=Check(struct let order=M.Boards_separated end)
module Full=struct let max_pieces=4 let squares=List.init 64(fun s->s mod 8,s/8) end
module EP=struct
  module V=M.Variables_with_copies(Full)(struct let copies=3 let order=M.Interleaved end)
  module B=Robdds.C68.Make(V)
  module G=M.Make_with_options(B)(Full)(struct let copies=3 let strategy=Robdds.Quotient.Filter end)
  module Q=Robdds.Quotient.Make(B)
  let point p=
    let module S=(val G.space p.M.material:G.Assignment) in
    B.conj(List.map(fun v->B.assertvar v(S.assignment p v))(S.variables E.Current))
  let run ()=
    let ep=M.position ~white_king:0 ~black_king:63 ~en_passant:5
      ~pieces:[E.White,E.Pawn,36;E.Black,E.Pawn,37] ~turn:E.White () in
    let mirror=A.reflect ep Chess.Symetries.MirrorFiles in
    assert(mirror.en_passant=Some 2);
    let module S=(val G.space ep.material:G.Assignment) in
    let module Encoding=struct
      include S
      let frame _ _=B.f let move _ _ _ _ _=B.f
      let en_passant _ _ _=B.f let castle _ _ _=B.f
      let pawn_start_rank=function E.White->1|E.Black->6
      let promotion_rank=function E.White->7|E.Black->0
    end in
    let module Y=Chess.Symetries.Make(B)(Encoding) in
    let variables copy=List.map(fun (bit,_)->bit,copy)(S.variables E.Current) in
    let group,c=Y.create ~variables ~domain:(B.disj[point ep;point mirror]) in
    assert(List.length group=2);
    let one=Q.canonicalize c (Q.rename (Q.variables c) 0 1 (point ep))
    and two=Q.canonicalize c (Q.rename (Q.variables c) 0 1 (point mirror)) in
    assert(B.equals one two);
    let module Castling=struct include Encoding let castle_right _ _=B.t end in
    let module Z=Chess.Symetries.Make(B)(Castling) in
    let group,c=Z.create ~variables ~domain:(point ep) in
    assert(group=[Chess.Symetries.Identity]);
    assert(B.equals (Q.canonicalize c (Q.rename variables 0 1 (point ep))) (point ep))
end
let ()=
  List.iter(fun g->
    List.iter(fun (x,y)->
      assert(Chess.Symetries.apply (Chess.Symetries.inverse g) (Chess.Symetries.apply g (x,y))=(x,y)))
      (List.init 64(fun s->s mod 8,s/8))
  ) Chess.Symetries.transforms;
  let orbit=A.run () in ignore(B.run ());
  List.iter(fun p->assert(A.canonical_flag p=B.canonical_flag p)) orbit;
  EP.run ()
