module K = Chess.King_rook
module B = Robdds.C68.Make(Chess.King_rook_symbolic.Var)
module S = Chess.King_rook_symbolic.Make(B)
let pos wk bk rook turn = K.{white_king=square wk; black_king=square bk; rook=Option.map square rook; turn}
let () =
  let explicit = K.build () in
  let table = S.build () in
  (* Référence exhaustive : états légaux, trait inclus et tour capturée. *)
  let expected = Array.make_matrix 2 2 0 in
  for wk = 0 to 63 do
    for bk = 0 to 63 do
      for rook = 0 to 64 do
        for turn = 0 to 1 do
          let p = K.{white_king=wk; black_king=bk;
            rook=(if rook = 64 then None else Some rook);
            turn=(if turn = 0 then White else Black)} in
          assert (S.is_valid p = K.valid p);
    if K.valid p then begin
            let result = match K.outcome explicit p with K.Mate_in _ -> 0 | K.Draw -> 1 in
            expected.(turn).(result) <- expected.(turn).(result) + 1
          end
        done
      done
    done
  done;
  let counts = S.counts table in
  assert (counts.white.winning = expected.(0).(0));
  assert (counts.white.drawn = expected.(0).(1));
  assert (counts.black.winning = expected.(1).(0));
  assert (counts.black.drawn = expected.(1).(1));
  let check p expected =
    assert (K.valid p);
    assert (K.outcome explicit p = expected);
    assert (S.outcome table p = expected)
  in
  let check_moves p =
    let normalize = List.sort Stdlib.compare in
    assert (normalize (S.moves table p) = normalize (K.moves p))
  in
  let mate1 = pos "c7" "a8" (Some "b1") K.White in
  check mate1 (K.Mate_in 1);
  let moves = S.best_moves table mate1 in
  assert (List.exists (fun m -> K.square_name m.K.to_square = "a1") moves);
  let line, repeat = S.principal_variation table mate1 in
  assert (List.length line = 1 && not repeat);
  let m = List.hd line in
  assert (m.K.piece = "Tour blanche" && K.square_name m.from_square = "b1");
  check m.position (K.Mate_in 0);
  check (pos "e1" "h8" (Some "a1") K.White) (K.Mate_in 19);
  (* Positions publiées et distances annoncées en coups blancs :
     https://chessmovefinder.com/learn/endgames/king-and-rook-checkmate
     Les distances ici comptent les demi-coups, soit 2n - 1. *)
  let source_cases = [
    "b6", "b8", "h1", 1, Some ("h1", "h8");
    "b6", "c8", "h1", 3, Some ("h1", "d1");
    "d3", "d6", "a5", 21, Some ("d3", "e4");
    "e1", "e5", "a1", 27, None;
    (* https://chessmind.ai/endgames/king-and-rook-vs-king *)
    "h8", "d4", "g6", 31, None;
  ] in
  List.iter (fun (wk, bk, rook, distance, first) ->
    let p = pos wk bk (Some rook) K.White in
    check p (K.Mate_in distance);
    Option.iter (fun (from_, to_) ->
      assert (List.exists (fun m -> K.square_name m.K.from_square = from_ &&
        K.square_name m.to_square = to_) (S.best_moves table p))) first
  ) source_cases;
  check (pos "c6" "a8" (Some "b7") K.Black) K.Draw;
  (* Le roi noir peut prendre la tour non protégée ; il reste roi contre
     roi et la partie est nulle. Ce n'est pas un pat : la capture est légale. *)
  let capture = pos "e1" "h8" (Some "g8") K.Black in
  check capture K.Draw;
  check_moves capture;
  let rook_capture = List.find (fun m ->
    m.K.capture && K.square_name m.from_square = "h8" &&
    K.square_name m.to_square = "g8") (S.best_moves table capture) in
  assert (rook_capture.position.rook = None);
  assert (rook_capture.position.turn = K.White);
  assert (S.outcome table rook_capture.position = K.Draw);
  assert (K.moves rook_capture.position = []);
  let bare_kings = pos "e1" "g8" None K.White in
  check bare_kings K.Draw;
  check_moves bare_kings;
  check_moves (pos "e1" "h8" (Some "a1") K.White);
  assert (not (K.valid (pos "e1" "e2" (Some "a1") K.White)));
  assert (not (K.valid (pos "e1" "h8" (Some "e1") K.White)));
  assert (not (K.valid (pos "e1" "h8" (Some "h1") K.White)));
  assert (try ignore (K.square "i1"); false with Invalid_argument _ -> true);
  let rng = Random.State.make [|13; 42|] in
  for i = 1 to 2000 do
    let p = K.{white_king=Random.State.int rng 64; black_king=Random.State.int rng 64;
      rook=Some (Random.State.int rng 64); turn=(if Random.State.bool rng then White else Black)} in
    assert (S.is_valid p = K.valid p);
    if K.valid p then begin
      assert (S.outcome table p = K.outcome explicit p);
      if i <= 250 then check_moves p
    end
  done
