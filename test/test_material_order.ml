module M = Chess.Material_endgames
module E = Chess.Endgames
module C = struct
  let max_pieces = 3
  let squares = List.init 9 (fun i -> i mod 3, i / 3)
end
module Check (O : sig val order : M.variable_order end) = struct
  module V = M.Variables_with_order(C)(O)
  module B = Robdds.C68.Make(V)
  module S = Chess.Symbolic_space.Make(B)
  module G = M.Make(B)(C)
  let run () =
    let copies = Robdds.Quotient.copies Chess.Symetries.default_strategy in
    let width = 6*C.max_pieces+4 in
    let variables = List.init (copies*width) (fun i -> i/copies, i mod copies)
      |> List.sort V.compare in
    List.iteri (fun rank v -> assert (V.index v = copies*width-1-rank)) variables;
    List.iter (fun v -> assert (V.equal v v && V.compare v v = 0)) variables;
    let source = [0,0; 1,0] and target = [0,1; 1,1] in
    let projection = S.create ~source ~target:source ~target_next:target in
    let identity = B.conj (List.map2 B.equal_var source target) in
    assert (B.count (source @ target) identity = 4);
    for bits = 0 to 3 do
      let point = B.conj (List.mapi (fun i v -> B.assertvar v (bits land (1 lsl i) <> 0)) source) in
      let image = S.after projection identity point in
      let preimage = S.before projection identity point in
      assert (B.equals image point && B.equals preimage point)
    done;
    let kings = G.solve (M.material ()) in
    let module A = (val kings.states : G.Assignment) in
    let expected = List.fold_left (fun n (x,y) -> n +
      List.length (List.filter (fun (a,b) -> max (abs (a-x)) (abs (b-y)) > 1) C.squares)
    ) 0 C.squares in
    List.iter (fun side ->
      let values = G.values kings side in
      assert (B.count (A.variables E.Current) values.valid = expected);
      assert (B.equals values.draw values.valid)
    ) [E.White; E.Black]
end
module A = Check(struct let order = M.Interleaved end)
module B = Check(struct let order = M.Boards_separated end)
module COrder = Check(struct let order = M.Coordinates_interleaved end)
module Default = M.Variables(C)
module Interleaved = M.Variables_with_order(C)(struct let order = M.Interleaved end)
module Separated = M.Variables_with_order(C)(struct let order = M.Boards_separated end)
module Coordinates = M.Variables_with_order(C)(struct let order = M.Coordinates_interleaved end)
let coordinate_rank bit =
  let square_bits=6*C.max_pieces in
  if bit>=square_bits then bit else
  let coordinate=bit/ C.max_pieces and slot=bit mod C.max_pieces in
  let transformed=match coordinate with 0->0 | 3->1 | 1->2 | 4->3 | 2->4 | 5->5 | _->assert false in
  transformed*C.max_pieces+slot
let () =
  let copies=Robdds.Quotient.copies Chess.Symetries.default_strategy in
  for bit = 0 to 21 do for copy = 0 to copies-1 do
    assert (Default.index (bit,copy) = Interleaved.index (bit,copy));
    assert (Default.index (bit,copy) = copies*22-1 - copies*bit - copy);
    assert (Separated.index (bit,copy) = copies*22-1 - copy*22 - bit);
    assert (Coordinates.index (bit,copy) = copies*22-1 - copies*coordinate_rank bit - copy)
  done done;
  A.run (); B.run (); COrder.run ()
