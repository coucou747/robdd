(* Comparaison exhaustive : https://oeis.org/A274683 et
   https://github.com/farshim/xegtb (table KBNK). Ce test est volontairement
   séparé de runtest car il calcule le point fixe complet. *)
module K = Chess.King_bishop_knight
module B = Robdds.C68.Make(K.Var)
module S = K.Make(B)
let sq = Chess.King_rook.square
let pos wk bk knight bishop = K.{white_king=sq wk; black_king=sq bk;
  knight=Some (sq knight); bishop=Some (sq bishop); turn=White}
let expected = [|1840;1200;3216;15960;39752;45192;48396;40408;42720;
  56240;95208;142084;189592;190296;139684;118004;114200;119780;127480;
  216552;350136;484868;576832;584456;729040;949808;1278384;1531500;
  1434268;859400;261004;33580;1104|]
let () =
  let r = S.build () in
  assert (S.complete r);
  Array.iteri (fun i expected ->
    match S.exact_mates r K.White (2*i+1) with
    | None -> assert false
    | Some positions -> assert (B.count (List.init 26 (fun i -> i,0)) positions = expected)
  ) expected;
  assert (S.totals ~present_only:true r = (10822184, Some 53320, 11188168, Some 2472416));
  assert (S.outcome r (pos "a1" "c1" "h6" "e1") = K.Mate_in 65);
  (* Same winning position under a half turn, away from its representative. *)
  assert (S.outcome r (pos "h8" "f8" "a3" "d8") = K.Mate_in 65);
  assert (S.outcome r (pos "h8" "e4" "d4" "f4") = K.Draw)
