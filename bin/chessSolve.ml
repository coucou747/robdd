let implementation = ref "c68"
let workers = ref 4
let segments = ref 256
module E=Chess.Endgames
module M=Chess.Material_endgames
module Square=Chess.King_rook
let color_name=function E.White -> "Blancs" | E.Black -> "Noirs"
let piece_name=function E.King -> "Roi" | E.Queen -> "Dame" | E.Rook -> "Tour"
  | E.Bishop -> "Fou" | E.Knight -> "Cavalier" | E.Pawn -> "Pion"
let piece_label color piece=
  let feminine=piece=E.Queen || piece=E.Rook in
  let adjective=match color,feminine with
    | E.White,true -> "blanche" | E.White,false -> "blanc"
    | E.Black,true -> "noire" | E.Black,false -> "noir" in
  piece_name piece ^ " " ^ adjective
let describe m=
  let label=piece_label m.M.color m.piece in
  let promotion=Option.fold ~none:"" ~some:(fun piece -> "=" ^ piece_name piece) m.promotion in
  let capture=Option.fold ~none:"" ~some:(fun (color,piece,sq) ->
    Printf.sprintf " (capture %s en %s)" (piece_label color piece) (Square.square_name sq)) m.capture in
  Printf.sprintf "%s %s-%s%s%s" label (Square.square_name m.from_square)
    (Square.square_name m.to_square) promotion capture
let ()=
  let canonicalization=ref "auto" and copies=ref 0 in
  let wk=ref "" and bk=ref "" and turn=ref "" and ep=ref "" and pieces=ref [] in
  let add color piece sq=pieces := (color,piece,Square.square sq):: !pieces in
  let options=["--workers", Arg.Set_int workers, "Travailleurs c68MT (défaut : 4)";
    "--segments", Arg.Set_int segments, "Segments c68MT (défaut : 256)";
    "--implementation",Arg.Symbol(["c68";"c68mt"],(:=) implementation),"Backend (défaut : c68)";
    "--canonicalization",Arg.Symbol("auto"::Robdds.Quotient.strategies,(:=) canonicalization),"Stratégie canonique";
    "--copies",Arg.Set_int copies,"Nombre de copies : 2 ou 3";
    "--white-king",Arg.Set_string wk,"Case du roi blanc";
    "--black-king",Arg.Set_string bk,"Case du roi noir";
    "--turn",Arg.Set_string turn,"Trait : white ou black";
    "--en-passant",Arg.Set_string ep,"Case de prise en passant (ex. f6), si le dernier coup l'autorise"] @
    List.concat_map (fun (name,piece) ->
      ["--" ^ name,Arg.String (add E.White piece),"Case d'une pièce blanche (option répétable)";
       "--white-" ^ name,Arg.String (add E.White piece),"Case d'une pièce blanche (option répétable)";
       "--black-" ^ name,Arg.String (add E.Black piece),"Case d'une pièce noire (option répétable)"])
      ["rook",E.Rook;"queen",E.Queen;"bishop",E.Bishop;"knight",E.Knight;"pawn",E.Pawn] in
  try
    Arg.parse options (fun value -> raise (Arg.Bad ("Argument inconnu : " ^ value)))
      "Finales génériques C68, sans droits de roque ; distances au mat en demi-coups";
    let turn=match !turn with "white" -> E.White | "black" -> E.Black
      | _ -> invalid_arg "--turn doit valoir white ou black" in
    let en_passant=if !ep="" then None else
      let sq=Square.square !ep in
      if sq/8<>(if turn=E.White then 5 else 2) then invalid_arg "Case de prise en passant incompatible avec le trait";
      Some (sq mod 8) in
    let position=M.position ?en_passant ~white_king:(Square.square !wk)
        ~black_king:(Square.square !bk) ~pieces:!pieces ~turn () in
    let capacity=List.length position.material in
    let module Options=struct
      let strategy=if !canonicalization="auto" then Chess.Symetries.default_strategy else Robdds.Quotient.of_string !canonicalization
      let copies=if !copies=0 then Robdds.Quotient.copies strategy else !copies
      let order=M.Interleaved
    end in
    if (Options.copies<>2 && Options.copies<>3) ||
       (Options.strategy<>Robdds.Quotient.Uncanonicalized && Options.copies<>3) ||
       Options.copies*(6*capacity+4)>256 then invalid_arg "capacité C68 dépassée pour ce nombre de copies";
    let module Config=struct let max_pieces=capacity let squares=List.init 64 (fun s -> s mod 8,s/8) end in
    let module V=M.Variables_with_copies(Config)(Options) in
    let module B=(val (if !implementation="c68mt" then (module Robdds.C68MT.Make(struct let workers = !workers let segments = !segments end)(V) : Robdds.Intf.S with type var = V.t) else (module Robdds.C68.Make(V) : Robdds.Intf.S with type var = V.t))) in
    let module Solver=M.Make_with_options(B)(Config)(Options) in
    if not (Solver.is_valid position) then invalid_arg "Position illégale pour le trait indiqué";
    let table=Solver.solve ~distances:true position.material in
    let module S=(val table.states : Solver.Assignment) in
    let count=B.count (S.variables E.Current) in
    let white=Solver.values table E.White and black=Solver.values table E.Black in
    Printf.printf "Positions du matériel saisi, deux traits réunis : %d gagnantes, %d perdantes, %d nulles (valeurs relatives au joueur au trait)\n"
      (count white.win+count black.win) (count white.lose+count black.lose) (count white.draw+count black.draw);
    (match Solver.outcome table position with
     | M.Draw -> print_endline "Résultat : partie nulle"
     | M.Unknown -> failwith "Classification complète attendue"
     | (M.Win | M.Lose) as value ->
         let winner=if value=M.Win then turn else if turn=E.White then E.Black else E.White in
         let plies=Option.get (Solver.distance table position) in
         Printf.printf "Résultat : mat forcé en %d demi-coups, victoire des %s\n" plies (color_name winner));
    print_endline "Meilleurs coups :";
    let best=Solver.best_moves table position in
    if best=[] then print_endline "  aucun" else
      List.iter (fun next -> Printf.printf "  %s\n" (describe (M.move position next))) best;
    print_endline "Ligne principale :";
    let line,repeated=Solver.principal_variation table position in
    ignore (List.fold_left (fun (i,current) next ->
      Printf.printf "%d. %s\n" i (describe (M.move current next));i+1,next) (1,position) line);
    if repeated then print_endline "Répétition de la position."
  with Invalid_argument message -> prerr_endline message;exit 2
