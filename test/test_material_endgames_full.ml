module E=Chess.Endgames
module M=Chess.Material_endgames
module Config=struct
  let max_pieces=3
  let squares=List.init 64 (fun s -> s mod 8,s/8)
end
module V=M.Variables(Config)
module B=Robdds.C68.Make(V)
module G=M.Make(B)(Config)
let p wk bk turn pieces=M.position ~white_king:wk ~black_king:bk ~turn ~pieces ()
let ()=
  let tables=G.solve_family ~distances:true ~on_material:(fun table ->
    Printf.printf "matériel %d pièces, %d pions : %d itérations\n%!"
      (fst (M.rank table.G.material)) (snd (M.rank table.material)) table.report.iterations) [] in
  assert (List.length tables=6);
  List.iter (fun table ->
    List.iter (fun color ->
      let v=G.values table color in
      assert (B.equals B.(v.win ||| v.lose ||| v.draw) v.valid);
      assert (B.equals B.(v.win &&& v.lose) B.f);
      assert (B.equals B.(v.win &&& v.draw) B.f);
      assert (B.equals B.(v.lose &&& v.draw) B.f)) [E.White;E.Black]) tables;
  let kings=Option.get (G.lookup (M.material ())) in
  assert (B.count (let module S=(val kings.states : G.Assignment) in S.variables E.Current) (G.values kings E.White).draw=3612);
  let rook=Option.get (G.lookup (M.material ~rooks:1 ())) in
  let explicit=Chess.King_rook.build () in
  let expected=Array.make_matrix 2 3 0 in
  for wk=0 to 63 do for bk=0 to 63 do for r=0 to 63 do
    for side=0 to 1 do
      let turn=if side=0 then Chess.King_rook.White else Chess.King_rook.Black in
      let state=Chess.King_rook.{white_king=wk;black_king=bk;rook=Some r;turn} in
      if Chess.King_rook.valid state then begin
        expected.(side).(0)<-expected.(side).(0)+1;
        let index=match Chess.King_rook.outcome explicit state with
          | Chess.King_rook.Mate_in _ -> 1 | Chess.King_rook.Draw -> 2 in
        expected.(side).(index)<-expected.(side).(index)+1
      end
    done
  done done done;
  let module S=(val rook.states : G.Assignment) in
  List.iteri (fun side color ->
    let v=G.values rook color in
    assert (B.count (S.variables E.Current) v.valid=expected.(side).(0));
    let won=if color=E.White then v.win else v.lose in
    assert (B.count (S.variables E.Current) won=expected.(side).(1));
    assert (B.count (S.variables E.Current) v.draw=expected.(side).(2))) [E.White;E.Black];
  assert (G.outcome rook (p 50 56 E.White [E.White,E.Rook,1])=M.Win);
  assert (G.outcome rook (p 7 9 E.Black [E.White,E.Rook,8])=M.Draw);
  let queen=Option.get (G.lookup (M.material ~queens:1 ())) in
  assert (G.outcome queen (p 42 56 E.Black [E.White,E.Queen,49])=M.Lose);
  assert (G.outcome queen (p 42 56 E.Black [E.White,E.Queen,50])=M.Draw);
  let pawn=Option.get (G.lookup (M.material ~pawns:1 ())) in
  assert (G.outcome pawn (p 42 56 E.White [E.White,E.Pawn,50])=M.Win);
  assert (G.outcome pawn (p 7 56 E.Black [E.White,E.Pawn,48])=M.Draw);
  List.iter (fun state ->
    let get p = match p.M.placement with [wk;bk;r] -> wk,bk,Some r | [wk;bk] -> wk,bk,None | _ -> assert false in
    let wk,bk,r=get state in
    let old=Chess.King_rook.{white_king=wk;black_king=bk;rook=r;
      turn=(if state.turn=E.White then White else Black)} in
    let expected=Chess.King_rook.moves old |> List.map (fun move ->
      let p=move.Chess.King_rook.position in p.white_king,p.black_king,p.rook) |> List.sort_uniq compare in
    let actual=G.successors state |> List.map get |> List.sort_uniq compare in
    assert (actual=expected))
    [p 50 56 E.White [E.White,E.Rook,1];p 7 9 E.Black [E.White,E.Rook,8];
     p 4 63 E.White [E.White,E.Rook,0]];
  let black=G.solve ~distances:true (M.material ~color:E.Black ~rooks:1 ()) in
  assert (G.outcome black (p 56 50 E.Black [E.Black,E.Rook,1])=M.Win)

let ()=
  let rook=Option.get (G.lookup (M.material ~rooks:1 ())) in
  let explicit=Chess.King_rook.build () in
  let rng=Random.State.make [|0xdead;0x68|] in
  for _=1 to 500 do
    let wk=Random.State.int rng 64 and bk=Random.State.int rng 64 and r=Random.State.int rng 64 in
    List.iter (fun side ->
      let state=Chess.King_rook.{white_king=wk;black_king=bk;rook=Some r;turn=side} in
      if Chess.King_rook.valid state then begin
        let expected=match Chess.King_rook.outcome explicit state with
          | Chess.King_rook.Mate_in n -> Some n | Chess.King_rook.Draw -> None in
        let turn=if side=Chess.King_rook.White then E.White else E.Black in
        assert (G.distance rook (p wk bk turn [E.White,E.Rook,r])=expected)
      end) [Chess.King_rook.White;Chess.King_rook.Black]
  done;
  let start=p 50 56 E.White [E.White,E.Rook,1] in
  assert (G.distance rook start=Some 1);
  let line,repeated=G.principal_variation rook start in
  assert (List.length line=1 && not repeated);
  let pawn=Option.get (G.lookup (M.material ~pawns:1 ())) in
  let start=p 42 56 E.White [E.White,E.Pawn,50] in
  let line,repeated=G.principal_variation pawn start in
  assert (not repeated && List.length line=Option.get (G.distance pawn start));
  let previous=ref start and promoted=ref false in
  List.iter (fun next ->
    let move=M.move !previous next in
    if move.promotion<>None then promoted:=true;
    let table=Option.get (G.lookup next.M.material) in
    let old=Option.get (G.lookup (!previous).M.material) in
    assert (G.distance table next=Option.map (fun n -> n-1) (G.distance old !previous));
    previous:=next) line;
  assert !promoted

let ()=
  (* Éviter le pat lors d'une promotion : la dame en b8 bloque toutes les
     cases du roi h1, alors que la tour laisse une échappatoire. *)
  let pawn=Option.get (G.lookup (M.material ~pawns:1 ())) in
  let queen=Option.get (G.lookup (M.material ~queens:1 ())) in
  let rook=Option.get (G.lookup (M.material ~rooks:1 ())) in
  assert (G.outcome queen (p 13 7 E.Black [E.White,E.Queen,57])=M.Draw);
  assert (G.outcome rook (p 13 7 E.Black [E.White,E.Rook,57])=M.Lose);
  let start=p 13 7 E.White [E.White,E.Pawn,49] in
  assert (G.outcome pawn start=M.Win);
  let best=G.best_moves pawn start in
  assert (best<>[]);
  assert (not (List.exists (fun next -> (M.move start next).promotion=Some E.Queen) best));
  List.iter (fun (table,last) ->
    let distances=Option.get table.G.distances in
    let complete=G.values table E.White in
    assert (B.equals (G.Solver.at_most distances E.White last).winning complete.win);
    assert (not (B.equals (G.Solver.at_most distances E.White (last-1)).winning complete.win)))
    [queen,19;rook,31]
