module Square = Chess.Square

module Make (B : Robdds.Intf.S with type var = Square.t) = struct
  open B
  include Chess.Board.Make (B)

  let pairs xs =
    let rec loop = function
      | [] -> []
      | x :: rest -> List.map (fun y -> x, y) rest @ loop rest
    in loop xs

  module Solutions = Set.Make (struct type t = int list let compare = Stdlib.compare end)

  (* Oracle indépendant : choisir une permutation des colonnes puis, pour les
     reines, vérifier qu'aucune paire n'est sur une même diagonale. *)
  let expected_solutions ~queens n =
    let rec generate row used placed result =
      if row = n then Solutions.add (List.rev placed) result else
      let rec choose col result =
        if col = n then result else
        let safe = not (List.mem col used) &&
          (not queens ||
           List.for_all (fun (old_row, old_col) ->
             abs (row - old_row) <> abs (col - old_col))
             (List.mapi (fun i c -> row - 1 - i, c) placed)) in
        let result = if safe then generate (row + 1) (col :: used) (col :: placed) result else result in
        choose (col + 1) result
      in choose 0 result
    in generate 0 [] [] Solutions.empty

  let actual_solutions n bdd =
    let result = ref Solutions.empty in
    let visited = ref 0 in
    iter (fun assignment ->
      incr visited;
      let columns = Array.make n (-1) in
      List.iter (fun ((row, col), occupied) ->
        if occupied then begin
          assert (columns.(row) = -1);
          columns.(row) <- col
        end) assignment;
      if not (Array.for_all (fun col -> col >= 0) columns) then
        failwith (Printf.sprintf "%s : affectation sans une pièce par ligne sur %d : %s"
          "plateau" n
          (String.concat "," (List.map (fun ((r, c), b) -> Printf.sprintf "(%d,%d)=%b" r c b) assignment)));
      result := Solutions.add (Array.to_list columns) !result
    ) (squares n) bdd;
    assert (!visited = Solutions.cardinal !result);
    !result

  (* Vérifie tous les plateaux jusqu'à 3 × 3, y compris ceux qui ne sont pas
     des permutations et ne pourraient donc pas apparaître dans l'oracle ci-dessus. *)
  let check_all_boards ~name ~queens n bdd =
    let vars = squares n in
    let count = 1 lsl (n * n) in
    for bits = 0 to count - 1 do
      let occupied (row, col) = bits land (1 lsl (row * n + col)) <> 0 in
      let selected = List.filter occupied vars in
      let valid = List.length selected = n &&
        List.for_all (fun ((r1, c1), (r2, c2)) ->
          r1 <> r2 && c1 <> c2 &&
          (not queens || abs (r1 - r2) <> abs (c1 - c2))) (pairs selected) in
      let actual = fetch occupied bdd in
      if actual <> valid then
        failwith (Printf.sprintf "%s : plateau %dx%d, masque %d : attendu %b, obtenu %b"
          name n n bits valid actual)
    done

  (* Oracle exhaustif indépendant : ni construction des contraintes ni
     dénombrement ROBDD ne sont réutilisés. *)
  let check_knights ~name n bdd =
    let vars = squares n in
    let expected = ref 0 in
    for bits = 0 to (1 lsl (n * n)) - 1 do
      let occupied (row, col) = bits land (1 lsl (row * n + col)) <> 0 in
      let selected = List.filter occupied vars in
      let valid = List.length selected = n &&
        List.for_all (fun ((r1, c1), (r2, c2)) ->
          let dr = abs (r1 - r2) and dc = abs (c1 - c2) in
          not ((dr = 1 && dc = 2) || (dr = 2 && dc = 1))) (pairs selected) in
      if valid then incr expected;
      if n <= 3 && fetch occupied bdd <> valid then
        failwith (Printf.sprintf "%s : cavaliers %dx%d, masque %d incorrect" name n n bits)
    done;
    let actual = B.count vars bdd in
    if actual <> !expected then
      failwith (Printf.sprintf "%s : %d cavaliers, attendu %d, obtenu %d" name n !expected actual)

  let run ~name ~max_size () =
    let rook_counts = [|1; 1; 2; 6; 24; 120; 720|] in
    let queen_counts = [|1; 1; 0; 0; 2; 10; 4|] in
    for n = 0 to max_size do
      List.iter (fun queens ->
        let bdd = position ~queens n in
        let expected = expected_solutions ~queens n in
        let expected_count = if queens then queen_counts.(n) else rook_counts.(n) in
        let kind = if queens then "reines" else "tours" in
        let count = B.count (squares n) bdd in
        if count <> expected_count then
          failwith (Printf.sprintf "%s : %d %s, attendu %d, obtenu %d" name n kind expected_count count);
        assert (Solutions.cardinal expected = expected_count);
        if not (Solutions.equal (actual_solutions n bdd) expected) then
          failwith (Printf.sprintf "%s : ensemble de solutions incorrect pour %d %s" name n kind);
        if n <= 3 then check_all_boards ~name ~queens n bdd
      ) [false; true]
    done;
    for n = 0 to min max_size 4 do
      check_knights ~name n (knights n)
    done
end

module Plain = Make (Robdds.Plain.Make (Square))
module Complemented = Make (Robdds.Complemented.Make (Square))
module Indexed_square = Square.Indexed (struct let size = 8 end)
module Table = Make (Robdds.Table.Make (Indexed_square))
module C_simple = Make (Robdds.C_simple.Make (Indexed_square))
module C64 = Make (Robdds.C64.Make (Indexed_square))
module C65 = Make (Robdds.C65.Make (Indexed_square))
module C66 = Make (Robdds.C66.Make (Indexed_square))
module C67 = Make (Robdds.C67.Make (Indexed_square))
module C68 = Make (Robdds.C68.Make (Indexed_square))

let () =
  Plain.run ~name:"plain" ~max_size:6 ();
  Complemented.run ~name:"complemented" ~max_size:6 ();
  Table.run ~name:"table" ~max_size:6 ();
  C_simple.run ~name:"c" ~max_size:6 ();
  C64.run ~name:"c64" ~max_size:6 ();
  C65.run ~name:"c65" ~max_size:6 ();
  C66.run ~name:"c66" ~max_size:6 ();
  C67.run ~name:"c67" ~max_size:6 ();
  C68.run ~name:"c68" ~max_size:6 ()
