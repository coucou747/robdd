module K = Chess.King_bishop_knight
let sq = Chess.King_rook.square
let pos wk bk knight bishop turn = K.{white_king=sq wk; black_king=sq bk;
  knight=Option.map sq knight; bishop=Option.map sq bishop; turn}

module Check (B : Robdds.Intf.S with type var = K.Var.t) = struct
  module S = K.Make(B)
  let run () =
    assert (S.is_valid (pos "b6" "a8" (Some "a6") (Some "d7") K.White));
    assert (S.is_valid (pos "a1" "h8" (Some "g8") (Some "c1") K.Black));
    assert (S.is_valid (pos "a1" "g8" None (Some "c1") K.White));
    assert (not (S.is_valid (pos "b6" "a8" (Some "a6") (Some "a6") K.White)));
    assert (not (S.is_valid (pos "a1" "b2" (Some "g8") (Some "c1") K.Black)));
    assert (not (S.is_valid (pos "b6" "a8" (Some "c7") (Some "d7") K.White)));
    assert (not (S.is_valid K.{white_king=64; black_king=0; knight=None; bishop=None; turn=White}))
end
module BC = Robdds.C68.Make(K.Var)
module BT = Robdds.Table.Make(K.Var)
module CheckC = Check(BC)
module CheckTable = Check(BT)
module S = K.Make(BC)
let () =
  CheckC.run (); CheckTable.run ();
  assert (try ignore (S.build ~max_plies:(-1) ()); false with Invalid_argument _ -> true);
  assert (S.material_positions () = (10875504, 13660584));
  let r = S.build ~max_plies:5 () in
  assert (not (S.complete r));
  assert (S.totals ~present_only:true r = (6256, None, 1072, None));
  assert (S.layer_counts r = [
    S.{turn=K.Black; plies=0; positions=464};
    S.{turn=K.White; plies=1; positions=1840};
    S.{turn=K.Black; plies=2; positions=312};
    S.{turn=K.White; plies=3; positions=1200};
    S.{turn=K.Black; plies=4; positions=296};
    S.{turn=K.White; plies=5; positions=3216}]);
  let check p expected = assert (S.outcome r p = expected) in
  (* Positions de la table de finales Lichess et de l'analyse de Leslie-Hurd :
     https://www.gilith.com/chess/endgames/kbn_k.html *)
  check (pos "b6" "a8" (Some "a6") (Some "c6") K.Black) (K.Mate_in 0);
  check (pos "b6" "a8" (Some "a6") (Some "d7") K.White) (K.Mate_in 1);
  check (pos "b6" "b8" (Some "c7") (Some "d7") K.White) (K.Mate_in 3);
  check (pos "b6" "a8" (Some "e6") (Some "d7") K.White) (K.Mate_in 5);
  (* L'OEIS A274683 donne le mat maximal en 33 coups pour cette position. *)
  check (pos "a1" "c1" (Some "h6") (Some "e1") K.White) K.Unknown;
  (* Nulle dans Lichess, mais pas encore prouvée au pli 5 : ne pas deviner. *)
  check (pos "h8" "e4" (Some "d4") (Some "f4") K.White) K.Unknown;
  (* KxC ou KxF mène à une finale matériellement nulle. *)
  check (pos "a1" "h8" (Some "g8") (Some "c1") K.Black) K.Draw;
  check (pos "a1" "h8" (Some "c1") (Some "g8") K.Black) K.Draw;
  check (pos "a1" "g8" None (Some "c1") K.White) K.Draw;
  (* Position de pat vérifiée avec la table de finales Lichess. *)
  check (pos "c7" "a8" (Some "h1") (Some "b6") K.Black) K.Draw;
  let count = function Some set -> BC.count (List.init 26 (fun i -> i,0)) set | None -> assert false in
  (* Séquence OEIS A274683, comptée sans quotient par les symétries. *)
  (* La préimage optimisée doit coïncider avec les relations publiques,
     qui appliquent elles-mêmes toutes les contraintes de validité. *)
  let checkmates = Option.get (S.exact_mates r K.Black 0) in
  let legal_preimages = List.map (fun relation -> S.before relation checkmates) (S.transitions K.White) in
  let legal_mate1 = BC.disj legal_preimages in
  assert (BC.equals legal_mate1 (Option.get (S.exact_mates r K.White 1)));
  assert (count (S.exact_mates r K.Black 0) = 464);
  assert (count (S.exact_mates r K.White 1) = 1840);
  assert (count (S.exact_mates r K.White 3) = 1200);
  assert (count (S.exact_mates r K.White 5) = 3216);
  assert (S.exact_mates r K.White 7 = None);
  assert (S.draws r K.White = None);
  assert (BC.count (List.init 26 (fun i -> i,0)) (S.known_draws r K.Black) > 0);
  assert (try ignore (S.exact_mates r K.White 2); false with Invalid_argument _ -> true);
  let visited = ref 0 and found = ref false in
  (match S.exact_mates r K.White 1 with
   | None -> assert false
   | Some set -> S.iter_positions K.White (fun p ->
       incr visited;
       if p = pos "b6" "a8" (Some "a6") (Some "d7") K.White then found := true) set);
  assert (!visited = 1840 && !found)
