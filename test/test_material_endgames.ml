module E=Chess.Endgames
module M=Chess.Material_endgames
open E
module type Factory = functor (V : Robdds.Intf.IndexedVariable) -> Robdds.Intf.S with type var = V.t
module Config = struct
  let max_pieces=5
  let squares=[0,0;1,0;2,0;7,0;0,1;1,1;2,1;7,1;4,1;4,2;4,3;5,3;
    2,4;4,4;5,4;7,4;5,5;0,6;1,6;2,6;5,6;0,7;1,7;2,7;7,7]
end
module Test(F:Factory)=struct
  module V=M.Variables(Config)
  module B=F(V)
  module G=M.Make(B)(Config)
  let p ?en_passant ?(wk=0) ?(bk=63) turn pieces =
    M.position ?en_passant ~white_king:wk ~black_king:bk ~pieces ~turn ()
  let legal a b =
    let module S=(val G.space a.M.material : G.Assignment) in
    let module D=(val G.space b.M.material : G.Assignment) in
    let arc=G.transition a.material b.material in
    B.fetch (fun (bit,copy) -> if copy=0 then S.assignment a (bit,0) else D.assignment b (bit,0)) (arc.relation a.turn)
  let valid p =
    let module S=(val G.space p.M.material : G.Assignment) in
    B.fetch (S.assignment p) (S.valid Current p.turn)
  let run () =
    let kings=M.material () in
    let kvk=G.solve kings in
    assert kvk.report.complete;
    assert (kvk.distances=None);
    let upgraded=G.solve ~distances:true kings in
    assert (upgraded==kvk && Option.is_some kvk.distances);
    assert (G.distance kvk (p White [])=None);
    assert (List.length (G.solve_up_to ~max_pieces:2 ())=1);
    assert (G.outcome kvk (p White [])=M.Draw);
    let v=G.values kvk White in
    assert (B.equals v.valid v.draw && B.equals v.win B.f && B.equals v.lose B.f);
    List.iter (fun piece ->
      let table=G.solve (M.normalize [White,King;Black,King;White,piece]) in
      assert (G.outcome table (p White [White,piece,8])=M.Draw)) [Knight;Bishop];
    let capture=p ~wk:63 ~bk:9 Black [White,Rook,8] in
    let captured=p ~wk:63 ~bk:8 White [] in
    assert (legal capture captured);
    assert (not (legal capture (p ~wk:63 ~bk:10 White [])));
    (* Le déplacement traverse l'autre tour dans l'ordre canonique. *)
    let from_=p White [White,Rook,8;White,Rook,10] in
    let to_=p Black [White,Rook,10;White,Rook,48] in
    assert (legal from_ to_);
    let changed=M.move from_ to_ in
    assert (changed.from_square=8 && changed.to_square=48 && changed.capture=None);
    let bad={to_ with M.placement=[0;63;48;10]} in
    assert (not (valid bad));
    assert (legal (p ~wk:63 ~bk:9 Black [White,Rook,8;White,Rook,50])
      (p ~wk:63 ~bk:8 White [White,Rook,50]));
    (* Les quatre promotions, avec et sans capture. *)
    let pawn=p ~wk:7 White [White,Pawn,49] in
    List.iter (fun piece ->
      assert (legal pawn (p ~wk:7 Black [White,piece,57]));
      let take=p ~wk:7 White [White,Pawn,49;Black,Rook,56] in
      assert (legal take (p ~wk:7 Black [White,piece,56]))) [Queen;Rook;Bishop;Knight];
    List.iter (fun piece ->
      assert (legal (p ~wk:7 ~bk:56 Black [Black,Pawn,9])
        (p ~wk:7 ~bk:56 White [Black,piece,1]))) [Queen;Rook;Bishop;Knight];
    assert (legal (p ~wk:7 ~bk:48 White [White,Queen,63;White,Pawn,49])
      (p ~wk:7 ~bk:48 Black [White,Queen,57;White,Queen,63]));
    assert (not (valid (p White [White,Pawn,56])));
    assert (legal (p White [White,Pawn,12]) (p Black [White,Pawn,28]));
    (* Prise en passant : source avec quatre bits EP, destination sans EP. *)
    let ep=p ~en_passant:5 White [White,Pawn,36;Black,Pawn,37] in
    let after=p Black [White,Pawn,45] in
    assert (valid ep && legal ep after);
    let changed=M.move ep after in
    assert (changed.capture=Some (Black,Pawn,37) && changed.from_square=36 && changed.to_square=45);
    assert (not (legal {ep with M.en_passant=None} after));
    assert (legal ep (p ~wk:8 Black [White,Pawn,36;Black,Pawn,37]));
    assert (not (legal ep (p ~wk:8 ~en_passant:5 Black [White,Pawn,36;Black,Pawn,37])));
    let double=p White [White,Pawn,12;Black,Pawn,29] in
    let next=p ~en_passant:4 Black [White,Pawn,28;Black,Pawn,29] in
    assert (legal double next);
    assert (not (legal double {next with M.en_passant=None}));
    assert (legal next (p White [Black,Pawn,20]));
    let pinned=p ~wk:34 ~en_passant:5 White [White,Pawn,36;Black,Pawn,37;Black,Rook,39] in
    assert (valid pinned);
    assert (not (legal pinned (p ~wk:34 Black [White,Pawn,45;Black,Rook,39])));
    (* Préimage d'une capture dans un espace plus petit. *)
    let module D=(val G.space captured.material : G.Assignment) in
    let singleton=B.conj (List.map (fun var -> B.assertvar var (D.assignment captured var)) (D.variables Current)) in
    let module S=(val G.space capture.material : G.Assignment) in
    let arc=G.transition capture.material captured.material in
    assert (B.fetch (S.assignment capture) (arc.before Black singleton));
    assert (not (B.fetch (S.assignment {capture with M.turn=White}) (arc.before White singleton)))
end
module Plain=Test(Robdds.Plain.Make)
module C68=Test(Robdds.C68.Make)
let () =
  assert (List.length (M.enumerate_materials ~max_pieces:3 ())=11);
  assert (List.length (M.enumerate_materials ~max_pieces:4 ())=66);
  let root=M.material ~pawns:1 ~rooks:1 () in
  let closure=M.closure [root] in
  List.iter (fun m -> List.iter (fun n -> assert (M.rank n < M.rank m)) (M.dependencies m)) closure;
  assert (List.hd closure=M.material ());
  Plain.run ();C68.run ()
