(* Les exemples autrefois présents dans les implémentations C sont vérifiés
   sur tous les backends et pour toutes les affectations des huit variables. *)
module Var = struct
  type t = int
  let compare = Int.compare
  let equal = Int.equal
  let pp = Format.pp_print_int
  let index i = if i < 0 || i > 7 then invalid_arg "variable" else 7 - i
end

module Make (B : Robdds.Intf.S with type var = int) = struct
  open B

  let variables = List.init 8 Fun.id
  let value bits i = bits land (1 lsl i) <> 0

  let check name bdd expected expected_count =
    let solutions = Array.make 256 false in
    for bits = 0 to 255 do
      let actual = fetch (value bits) bdd in
      if actual <> expected (value bits) then
        failwith (Printf.sprintf "%s : affectation %d incorrecte" name bits)
    done;
    assert (count variables bdd = expected_count);
    let visited = ref 0 in
    iter (fun assignment ->
      let bits = List.fold_left (fun bits (var, set) ->
        if set then bits lor (1 lsl var) else bits) 0 assignment in
      assert (not solutions.(bits));
      solutions.(bits) <- true;
      incr visited
    ) variables bdd;
    assert (!visited = expected_count);
    for bits = 0 to 255 do
      assert (solutions.(bits) = expected (value bits))
    done

  let run () =
    (* C64/C68 : conjonction des sept premières variables. La huitième,
       construite par l'ancien exemple, ne participe pas à la formule. *)
    check "conjonction" (conj (List.init 7 asserttrue))
      (fun x -> List.for_all x (List.init 7 Fun.id)) 2;

    (* C65/C66/C67 : exactement une des variables 0 et 1, et 2, 3, 4, 7.
       Les variables 5 et 6 sont libres. *)
    let a = asserttrue 0 &&& assertfalse 1 in
    let b = asserttrue 1 &&& assertfalse 0 in
    let formula = asserttrue 7 &&& ((a &&& conj (List.map asserttrue [2; 3; 4])) |||
                                    (b &&& conj (List.map asserttrue [2; 3; 4]))) in
    check "formule mixte" formula
      (fun x -> x 7 && x 2 && x 3 && x 4 && (x 0 <> x 1)) 8;

    (* Exemple C64 : les quatre cases du plateau 2 × 2 sont vides, avec
       une variable d'occupation et une variable de couleur par case. *)
    let empty_board = conj (List.init 8 (fun i -> assertvar i (i mod 2 = 0))) in
    check "plateau vide" empty_board
      (fun x -> List.for_all (fun i -> x i = (i mod 2 = 0)) variables) 1
end

module Plain = Make (Robdds.Plain.Make (Var))
module Complemented = Make (Robdds.Complemented.Make (Var))
module Table = Make (Robdds.Table.Make (Var))
module C_simple = Make (Robdds.C_simple.Make (Var))
module C64 = Make (Robdds.C64.Make (Var))
module C65 = Make (Robdds.C65.Make (Var))
module C66 = Make (Robdds.C66.Make (Var))
module C67 = Make (Robdds.C67.Make (Var))
module C68 = Make (Robdds.C68.Make (Var))
module C68_noalloc = Make (Robdds.C68_noalloc.Make (Var))

let run name test =
  try test () with exn ->
    Printf.eprintf "Échec de l'implémentation %s\n%!" name;
    raise exn

let () =
  run "Plain" Plain.run;
  run "Complemented" Complemented.run;
  run "Table" Table.run;
  run "C_simple" C_simple.run;
  run "C64" C64.run;
  run "C65" C65.run;
  run "C66" C66.run;
  run "C67" C67.run;
  run "C68" C68.run;
  run "C68_noalloc" C68_noalloc.run
