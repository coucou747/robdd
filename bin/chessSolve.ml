module K = Chess.King_rook
module B = Robdds.C68.Make (Chess.King_rook_symbolic.Var)
module Solver = Chess.King_rook_symbolic.Make (B)
let () =
  let wk = ref "" and bk = ref "" and rook = ref "" and turn = ref "" in
  let options = [
    "--white-king", Arg.Set_string wk, "Case du roi blanc";
    "--black-king", Arg.Set_string bk, "Case du roi noir";
    "--rook", Arg.Set_string rook, "Case de la tour blanche";
    "--turn", Arg.Set_string turn, "Trait : white ou black"] in
  Arg.parse options (fun s -> raise (Arg.Bad ("Argument inconnu : " ^ s))) "Roi et tour contre roi";
  try
    let turn = match !turn with "white" -> K.White | "black" -> K.Black | _ -> invalid_arg "--turn doit valoir white ou black" in
    let p = K.{white_king=square !wk; black_king=square !bk; rook=Some (square !rook); turn} in
    if not (Solver.is_valid p) then invalid_arg "Position illégale pour le trait indiqué";
    let table = Solver.build () in
    let counts = Solver.counts table in
    Printf.printf "Positions légales (traits distincts, tour capturée incluse) : %d gagnantes pour les Blancs, %d nulles\n"
      (counts.white.winning + counts.black.winning) (counts.white.drawn + counts.black.drawn);
    (match Solver.outcome table p with K.Draw -> print_endline "Résultat : partie nulle"
     | K.Mate_in n -> Printf.printf "Résultat : mat forcé en %d demi-coups\n" n);
    let print_move m = Printf.printf "%s %s-%s%s" m.K.piece (K.square_name m.from_square)
      (K.square_name m.to_square) (if m.capture then " (tour blanche capturée)" else "") in
    let best = Solver.best_moves table p in
    print_endline "Meilleurs coups :";
    if best = [] then print_endline "  aucun" else List.iter (fun m -> print_string "  "; print_move m; print_newline ()) best;
    let line, repeated = Solver.principal_variation table p in
    print_endline "Ligne principale :";
    List.iteri (fun i m -> Printf.printf "%d. " (i+1); print_move m; print_newline ()) line;
    if repeated then print_endline "Répétition de la position."
  with Invalid_argument s -> prerr_endline s; exit 2
