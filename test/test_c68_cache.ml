module V = struct
  type t = int
  let compare = Int.compare
  let equal = Int.equal
  let pp = Format.pp_print_int
  let index i = 31 - i
end
module Test (B : Robdds.Intf.S with type var = int) = struct
  open B
  let run backend =
    let open Robdds.C_stats in
    c68_cache_clear backend;
    let exercise () =
      let a = asserttrue 18 and b = asserttrue 17 in
      let ab = a &&& b in
      let before = c68_cache_stats backend in
      let ba = b &&& a in
      let after = c68_cache_stats backend in
      assert (after.hits_new > before.hits_new || after.hits_old > before.hits_old);
      assert (equals ab ba);
      let root = conj [ab; not' (asserttrue 7); asserttrue 2] in
      let expected = count [2;7;17;18] root in
      assert (expected = 1);
      let removed = remove_variables (VarsSet.singleton 17) root in
      assert (count [2;7;18] removed = 1);
      assert (equals (a ||| b) (not' (not' a &&& not' b)));
      c68_cache_clear backend;
      Gc.full_major ();
      assert (count [2;7;17;18] root = expected);
      assert (count [2;7;17;18] (not' root) = 15)
    in
    exercise ();
    Gc.full_major (); Gc.full_major ();
    c68_cache_clear backend;
    assert ((c68_cache_stats backend).live_nodes = 0L)
end
module A = Test (Robdds.C68.Make(V))
module B = Test (Robdds.C68_noalloc.Make(V))
module Stress (B : Robdds.Intf.S with type var = int) = struct
  open B
  let run backend =
    let root = conj (List.init 16 (fun i -> assertvar i (i mod 3 = 0))) in
    for i = 1 to 300 do
      let r = (root ||| asserttrue 19) &&& not' (asserttrue 20) in
      if i mod 7 = 0 then Robdds.C_stats.c68_cache_clear backend;
      if i mod 19 = 0 then Gc.full_major ();
      assert (count (List.init 16 Fun.id) root = 1);
      assert (fetch (fun v -> v = 19) r)
    done
end
module SA = Stress (Robdds.C68.Make(V))
module SB = Stress (Robdds.C68_noalloc.Make(V))
let () =
  A.run Robdds.C_stats.C68;
  B.run Robdds.C_stats.C68_noalloc;
  let d = Domain.spawn (fun () -> A.run Robdds.C_stats.C68) in
  B.run Robdds.C_stats.C68_noalloc;
  Domain.join d;
  let d = Domain.spawn (fun () -> SA.run Robdds.C_stats.C68; SB.run Robdds.C_stats.C68_noalloc) in
  SA.run Robdds.C_stats.C68; SB.run Robdds.C_stats.C68_noalloc;
  Domain.join d;
  Gc.full_major (); Gc.full_major ();
  List.iter (fun backend ->
    Robdds.C_stats.c68_cache_clear backend;
    assert ((Robdds.C_stats.c68_cache_stats backend).live_nodes = 0L)
  ) [Robdds.C_stats.C68; Robdds.C_stats.C68_noalloc]
