module Make (B : Robdds.Intf.S with type var = Connect4.Case.t) = struct
  module Solver = Connect4.Solver.Make (B)

  let run () =
    let _, vars, layers, (won, lost, draw) = Solver.won false 2 2 2 in
    let counts = List.map (fun (_, states, won, lost, draw) ->
      (B.count vars states, B.count vars won, B.count vars lost, B.count vars draw)) layers in
    (* Sur un plateau 2 x 2, le premier joueur gagne à son deuxième coup :
       4 premiers coups, 12 réponses, puis 12 positions gagnantes distinctes. *)
    assert (counts = [(0, 12, 0, 0); (12, 0, 0, 0); (4, 0, 0, 0); (1, 0, 0, 0)]);
    assert (B.count vars won = 17);
    assert (B.count vars lost = 0);
    assert (B.count vars draw = 0);
    (* La racine classée par négamax doit être le plateau vide, avec le
       premier joueur aux traits, pas seulement une autre position gagnante. *)
    let empty_board _ = false in
    assert (B.fetch empty_board won);
    assert (not (B.fetch empty_board lost));
    assert (not (B.fetch empty_board draw));
    let _, vars, layers, (won, lost, draw) = Solver.won true 2 2 2 in
    let counts = List.map (fun (_, states, won, lost, draw) ->
      (B.count vars states, B.count vars won, B.count vars lost, B.count vars draw)) layers in
    assert (counts = [(0, 6, 0, 0); (4, 0, 0, 0); (2, 0, 0, 0); (1, 0, 0, 0)]);
    assert (B.count vars won = 7);
    assert (B.count vars lost = 0);
    assert (B.count vars draw = 0);
    assert (B.fetch empty_board won);
    assert (not (B.fetch empty_board lost));
    assert (not (B.fetch empty_board draw))
end

module Plain = Make (Robdds.Plain.Make (Connect4.Case))
module Complemented = Make (Robdds.Complemented.Make (Connect4.Case))
module Table = Make (Robdds.Table.Make (Connect4.Case))
module Indexed_case = Connect4.Case.Indexed (struct let width = 2 let height = 2 end)
module C_simple = Make (Robdds.C_simple.Make (Indexed_case))
module C64 = Make (Robdds.C64.Make (Indexed_case))
module C65 = Make (Robdds.C65.Make (Indexed_case))
module C66 = Make (Robdds.C66.Make (Indexed_case))
module C67 = Make (Robdds.C67.Make (Indexed_case))
module C68 = Make (Robdds.C68.Make (Indexed_case))
module C68_noalloc = Make (Robdds.C68_noalloc.Make (Indexed_case))
let run name test =
  try test () with exn ->
    Printf.eprintf "Échec de l'implémentation %s\n%!" name;
    raise exn

let () =
  run "Plain" Plain.run; run "Complemented" Complemented.run; run "Table" Table.run;
  run "C_simple" C_simple.run; run "C64" C64.run; run "C65" C65.run; run "C66" C66.run; run "C67" C67.run; run "C68" C68.run; run "C68_noalloc" C68_noalloc.run
