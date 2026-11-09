module Var = struct
  type t = int
  let compare = Int.compare
  let equal = Int.equal
  let pp = Format.pp_print_int
  let index i = if i < 0 || i > 3 then invalid_arg "variable hors limites" else 3 - i
end

module Make (B : Robdds.Intf.S with type var = int) = struct
  open B

  let run () =
    let vars = [0; 1; 2; 3] in
    let clauses = [
      disj [assertfalse 0; asserttrue 1];
      disj [asserttrue 1; asserttrue 2];
      disj [assertfalse 2; asserttrue 3];
      disj [assertfalse 0; assertfalse 3];
      disj [asserttrue 0; asserttrue 2; asserttrue 3];
      disj [assertfalse 1; assertfalse 2; assertfalse 3];
    ] in
    let formula = conj clauses in
    let via_fold = List.fold_left (&&&) t clauses in
    assert (equals formula via_fold);
    let expected assignment =
      let x i = assignment i in
      (not (x 0) || x 1) &&
      (x 1 || x 2) &&
      (not (x 2) || x 3) &&
      (not (x 0) || not (x 3)) &&
      (x 0 || x 2 || x 3) &&
      (not (x 1) || not (x 2) || not (x 3))
    in
    let expected_count = ref 0 in
    for bits = 0 to 15 do
      let assignment i = bits land (1 lsl i) <> 0 in
      let value = expected assignment in
      if value then incr expected_count;
      assert (fetch assignment formula = value)
    done;
    assert (count vars formula = !expected_count);
    let disjunction = disj clauses in
    let via_or_fold = List.fold_left (|||) f clauses in
    assert (equals disjunction via_or_fold);
    for bits = 0 to 15 do
      let assignment i = bits land (1 lsl i) <> 0 in
      assert (fetch assignment disjunction = List.exists (fun clause -> fetch assignment clause) clauses)
    done
end

module C = Make (Robdds.C_simple.Make (Var))
module C64 = Make (Robdds.C64.Make (Var))
module C65 = Make (Robdds.C65.Make (Var))
module C66 = Make (Robdds.C66.Make (Var))
module C67 = Make (Robdds.C67.Make (Var))
module C68 = Make (Robdds.C68.Make (Var))

let () = C.run (); C64.run (); C65.run (); C66.run (); C67.run (); C68.run ()
