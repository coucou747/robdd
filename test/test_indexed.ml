module Var = struct
  type t = int
  let compare = Int.compare
  let equal = Int.equal
  let pp = Format.pp_print_int
  let index i = if i < 0 || i > 15 then invalid_arg "variable hors limites" else 15 - i
end
module Make (B : Robdds.Intf.S with type var = int) = struct
  open B
  let run () =
    let original = asserttrue 0 &&& assertfalse 2 in
    let before = Robdds.C_stats.node_calls () in
    let same = rename_variables VarsMap.empty original in
    assert (Robdds.C_stats.node_calls () = before);
    assert (equals same original);
    let renamed = rename_variables (VarsMap.singleton 0 1) original in
    for bits = 0 to 7 do
      let get i = bits land (1 lsl i) <> 0 in
      assert (fetch get renamed = (get 1 && not (get 2)))
    done;
    (* La variable 0 est dans les métadonnées, mais pas dans le support. *)
    let stale = (asserttrue 0 &&& f) ||| asserttrue 3 in
    let before = Robdds.C_stats.node_calls () in
    let result = rename_variables (VarsMap.singleton 0 3) stale in
    assert (Robdds.C_stats.node_calls () = before);
    assert (equals result (asserttrue 3));
    assert (try ignore (rename_variables (VarsMap.singleton 0 4) original); false
            with Invalid_argument _ -> true)
end
module A = Make (Robdds.C_simple.Make (Var))
module B = Make (Robdds.C64.Make (Var))
module C = Make (Robdds.C65.Make (Var))
module D = Make (Robdds.C66.Make (Var))
module E = Make (Robdds.C67.Make (Var))
module F = Make (Robdds.C68.Make (Var))

module Collision = struct
  include Var
  let index _ = 0
end
module Reversed = struct
  include Var
  let index i = i
end
module Negative = struct
  include Var
  let index _ = -1
end
module Large = struct
  include Var
  let index _ = 0x80000000
end
module High = struct
  include Var
  let index i = 0x7fffffff - i
end
module Bad_collision = Robdds.C_simple.Make (Collision)
module Bad_reversed = Robdds.C_simple.Make (Reversed)
module Bad_negative = Robdds.C_simple.Make (Negative)
module Bad_large = Robdds.C_simple.Make (Large)
module High64 = Robdds.C64.Make (High)

let () =
  A.run (); B.run (); C.run (); D.run (); E.run (); F.run ();
  assert (try ignore Bad_collision.(asserttrue 0 &&& asserttrue 1); false with Invalid_argument _ -> true);
  assert (try ignore Bad_reversed.(asserttrue 0 &&& asserttrue 1); false with Invalid_argument _ -> true);
  assert (try ignore (Bad_negative.asserttrue 0); false with Invalid_argument _ -> true);
  assert (try ignore (Bad_large.asserttrue 0); false with Invalid_argument _ -> true);
  let open High64 in
  let value = asserttrue 0 &&& assertfalse 1 in
  assert (fetch (fun i -> i = 0) value);
  assert (not (fetch (fun _ -> true) value));
  assert (count [0; 1] value = 1)
