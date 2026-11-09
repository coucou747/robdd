module Make (B : Robdds.Intf.S with type var = Square.t) = struct
  open B

  let squares n =
    List.init n (fun row -> List.init n (fun col -> row, col)) |> List.concat

  let pairs xs =
    let rec loop = function
      | [] -> []
      | x :: rest -> List.map (fun y -> x, y) rest @ loop rest
    in loop xs

  let all = function [] -> t | clauses -> conj clauses
  let any = function [] -> f | clauses -> disj clauses
  let at_most_one vars =
    pairs vars |> List.map (fun (a, b) -> not' (asserttrue a &&& asserttrue b))
  let exactly_one vars = any (List.map asserttrue vars) :: at_most_one vars

  (* Une tour par ligne et par colonne. Pour les reines, on interdit aussi
     chaque paire de cases situées sur une même diagonale. *)
  let position ~queens n =
    let rows = List.init n (fun row -> List.init n (fun col -> row, col)) in
    let cols = List.init n (fun col -> List.init n (fun row -> row, col)) in
    let lines = List.concat_map exactly_one (rows @ cols) in
    let diagonals =
      if not queens then [] else
      pairs (squares n)
      |> List.filter (fun ((r1, c1), (r2, c2)) -> abs (r1 - r2) = abs (c1 - c2))
      |> List.map (fun (a, b) -> not' (asserttrue a &&& asserttrue b))
    in all (lines @ diagonals)

  (* Exactement [count] cases occupées, avec partage des sous-problèmes. *)
  let exactly count vars =
    let vars = Array.of_list vars in
    let memo = Hashtbl.create 128 in
    let rec build i remaining =
      if remaining < 0 || remaining > Array.length vars - i then f
      else if i = Array.length vars then t
      else match Hashtbl.find_opt memo (i, remaining) with
        | Some bdd -> bdd
        | None ->
            let v = vars.(i) in
            let result = (asserttrue v &&& build (i + 1) (remaining - 1)) |||
                         (assertfalse v &&& build (i + 1) remaining) in
            Hashtbl.add memo (i, remaining) result;
            result
    in build 0 count

  let knights n =
    let vars = squares n in
    let attacks = pairs vars |> List.filter (fun ((r1, c1), (r2, c2)) ->
      let dr = abs (r1 - r2) and dc = abs (c1 - c2) in
      (dr = 1 && dc = 2) || (dr = 2 && dc = 1)) in
    let clauses = List.map (fun (a, b) -> not' (asserttrue a &&& asserttrue b)) attacks in
    all (exactly n vars :: clauses)

end
