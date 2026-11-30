module V = struct
  type t = int
  let compare = Int.compare
  let equal = Int.equal
  let pp = Format.pp_print_int
  let index i = if i < 0 || i > 255 then invalid_arg "variable" else 255-i
end
module Test (B : Robdds.Intf.S with type var = int) = struct
  open B
  let formulas () =
    let x=asserttrue 0 and y=asserttrue 1 and p=asserttrue 250 and q=asserttrue 255 in
    [t; f; x; not' x; p; not' p; x &&& y; x ||| p; p &&& q;
     (x &&& p) ||| (not' x &&& q); (y ||| p) &&& (not' p ||| q)]
  let run () =
    let sets = List.map VarsSet.from_list [[];[0];[1];[250];[255];[0;250];[0;1;250;255];[42]] in
    let fs=formulas () in
    List.iter (fun set -> List.iter (fun a -> List.iter (fun b ->
      let expected=remove_variables set (a &&& b) in
      let result=and_exists set a b in
      assert (equals result expected);
      assert (equals result (and_exists set b a))
    ) fs) fs) sets;
    let x=asserttrue 250 in
    let set=VarsSet.singleton 250 in
    assert (equals (and_exists set x x) t);
    assert (equals (and_exists set t x) t);
    assert (equals (and_exists set x (not' x)) f)
  let wide () =
    let vars=[0;2;5;31;120;255;300;420] in
    let parity=List.fold_left(fun acc var->
      let bit=asserttrue var in
      (acc &&& not' bit) ||| (not' acc &&& bit)
    )f vars in
    let guard=(assertfalse 5 ||| asserttrue 420) &&& (asserttrue 120 ||| assertfalse 300) in
    let sets=List.map VarsSet.from_list [vars;[420;255;5];[300];[121];[]] in
    List.iter(fun set->
      List.iter(fun (a,b)->
        let expected=remove_variables set (a &&& b) in
        assert(equals expected (and_exists set a b));
        assert(equals expected (and_exists set b a))
      )[parity,guard;not' parity,not' guard;parity,parity;parity,not' parity;t,not' parity]
    )sets
  let stress backend =
    let a=(asserttrue 0 &&& asserttrue 2) ||| asserttrue 250 in
    let b=(asserttrue 1 &&& asserttrue 3) ||| assertfalse 255 in
    for i=0 to 99 do
      let set=VarsSet.from_list (if i mod 2=0 then [0;250] else [1;255]) in
      let result=and_exists set a b in
      assert (equals result (remove_variables set (a &&& b)));
      if i mod 7=0 then Robdds.C_stats.c68_cache_clear backend;
      if i mod 11=0 then Gc.full_major ()
    done
  let cache backend =
    Robdds.C_stats.c68_cache_clear backend;
    let a=(asserttrue 0 &&& asserttrue 2) ||| asserttrue 250 in
    let b=(asserttrue 1 &&& asserttrue 3) ||| assertfalse 255 in
    let set=VarsSet.from_list [0;1] in
    let root=and_exists set a b in
    let before=Robdds.C_stats.c68_and_exists_cache_stats backend in
    (* Identical quantified sets must survive operands with empty support. *)
    ignore (and_exists set t t);
    let same=and_exists (VarsSet.from_list [1;0]) b a in
    let after=Robdds.C_stats.c68_and_exists_cache_stats backend in
    assert (equals root same);
    assert (after.variable_set_changes=before.variable_set_changes);
    assert (Int64.add after.cache.hits_new after.cache.hits_old >
            Int64.add before.cache.hits_new before.cache.hits_old);
    ignore (and_exists (VarsSet.singleton 2) a b);
    let changed=Robdds.C_stats.c68_and_exists_cache_stats backend in
    assert (changed.variable_set_changes=Int64.succ after.variable_set_changes);
    Robdds.C_stats.c68_cache_clear backend;
    Gc.full_major ();
    assert (equals root (remove_variables set (a &&& b)))
end
module Plain=Test(Robdds.Plain.Make(V))
module Complemented=Test(Robdds.Complemented.Make(V))
module Wide_index=struct
  include V
  let index i=511-i
end
module Table=Test(Robdds.Table.Make(Wide_index))
module C=Test(Robdds.C_simple.Make(V))
module C64=Test(Robdds.C64.Make(V))
module C65=Test(Robdds.C65.Make(V))
module C66=Test(Robdds.C66.Make(V))
module C67=Test(Robdds.C67.Make(V))
module C68=Test(Robdds.C68.Make(V))
module Noalloc=Test(Robdds.C68_noalloc.Make(V))
let () =
  List.iter (fun f -> f ()) [Plain.run;Complemented.run;Table.run;C.run;C64.run;C65.run;C66.run;C67.run;C68.run;Noalloc.run];
  Complemented.wide ();
  Table.wide ();
  C68.cache Robdds.C_stats.C68; Noalloc.cache Robdds.C_stats.C68_noalloc;
  let d=Domain.spawn (fun () -> C68.stress Robdds.C_stats.C68;Noalloc.stress Robdds.C_stats.C68_noalloc) in
  C68.stress Robdds.C_stats.C68;Noalloc.stress Robdds.C_stats.C68_noalloc;
  Domain.join d;
  Gc.full_major ();Gc.full_major ();
  List.iter (fun backend ->
    Robdds.C_stats.c68_cache_clear backend;
    assert ((Robdds.C_stats.c68_cache_stats backend).live_nodes=0L)
  ) [Robdds.C_stats.C68;Robdds.C_stats.C68_noalloc]
