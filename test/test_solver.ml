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
    let _, vars, layers, (won, lost, draw) = Solver.won true 2 2 2 in
    let counts = List.map (fun (_, states, won, lost, draw) ->
      (B.count vars states, B.count vars won, B.count vars lost, B.count vars draw)) layers in
    assert (counts = [(0, 6, 0, 0); (4, 0, 0, 0); (2, 0, 0, 0); (1, 0, 0, 0)]);
    assert (B.count vars won = 7);
    assert (B.count vars lost = 0);
    assert (B.count vars draw = 0)
end

module Plain = Make (Robdds.Plain.Make (Connect4.Case))
module Complemented = Make (Robdds.Complemented.Make (Connect4.Case))
module Table = Make (Robdds.Table.Make (Connect4.Case))
let () = Plain.run (); Complemented.run (); Table.run ()
