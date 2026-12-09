module Var = struct
  type t=int
  let compare=Int.compare
  let equal=(=)
  let pp=Format.pp_print_int
  let index v=63-v
end
module Check(B:Robdds.Intf.S with type var=int) = struct
  let run () =
    let open B in
    assert(count_nodes t=0 && count_nodes f=0);
    let shared=conj(List.init 8 (fun i->asserttrue(i+2))) in
    let a=asserttrue 0 and b=asserttrue 1 in
    let graph=((a &&& b) &&& shared) ||| ((not' a &&& not' b) &&& shared) in
    assert(count_nodes shared=8);
    assert(count_nodes graph=11);
    assert(count_nodes (not' graph)=11);
    assert(count_nodes graph=11);
    let module M=Robdds.Monitored_robdd.Make(B) in
    let lookup name = match List.find_opt (fun (s:M.stat)->s.operation=name) (M.snapshot()) with
      | None->0L | Some s->assert(s.seconds>=0.); s.calls in
    assert(B.equals (M.conj [a;b]) (a &&& b));
    assert(lookup "conj"=1L && lookup "AND"=0L);
    ignore(M.(&&&) a b); assert(lookup "AND"=1L);
    ignore(M.and_exists (M.VarsSet.from_list [0]) a b);
    assert(lookup "AndExists"=1L && lookup "AND"=1L);
    assert(M.count_nodes graph=11 && lookup "count_nodes"=1L);
    assert(try M.iter (fun _->raise Exit) [] M.t; false with Exit->true);
    assert(lookup "iter"=1L);
    M.reset(); assert(M.snapshot()=[])
end
module Plain=Check(Robdds.Plain.Make(Var))
module Complemented=Check(Robdds.Complemented.Make(Var))
module Table=Check(Robdds.Table.Make(Var))
module C=Check(Robdds.C_simple.Make(Var))
module C64=Check(Robdds.C64.Make(Var))
module C65=Check(Robdds.C65.Make(Var))
module C66=Check(Robdds.C66.Make(Var))
module C67=Check(Robdds.C67.Make(Var))
module C68=Check(Robdds.C68.Make(Var))
module C68_noalloc=Check(Robdds.C68_noalloc.Make(Var))
module C68MT=Check(Robdds.C68MT.Make(struct let workers=4 let segments=16 end)(Var))
let () =
  List.iter (fun run->run()) [Plain.run;Complemented.run;Table.run;C.run;C64.run;
    C65.run;C66.run;C67.run;C68.run;C68_noalloc.run;C68MT.run];
  let module Compact=Robdds.Table.Make(Var) in
  assert(Compact.count_nodes (Compact.asserttrue 63)=0);
  assert(Compact.count_nodes (Compact.asserttrue 58)=0);
  assert(Compact.count_nodes (Compact.asserttrue 57)=1);
  let high=Compact.asserttrue 57 and low=Compact.asserttrue 58 in
  let both=Compact.(&&&) high low in
  let projected=Compact.remove_variables (Compact.VarsSet.singleton 57) both in
  assert(Compact.equals projected low && Compact.count_nodes projected=0);
  let moved=Compact.rename_variables (Compact.VarsMap.singleton 58 57) low in
  assert(Compact.equals moved high && Compact.count_nodes moved=1);
  (* Leave a gap of several bitmap pages between two live nodes. *)
  for i=1 to 2048 do ignore (Compact.asserttrue (-i)) done;
  Gc.full_major ();
  let sparse=Compact.(&&&) (Compact.asserttrue (-2049)) high in
  assert(Compact.count_nodes sparse=2);
  assert(Compact.count_nodes (Compact.not' sparse)=2);
  assert(Compact.count_nodes high=1);
  (* A shared synthetic DAG makes exponential traversal immediately visible.
     It also checks that the visited cache is recreated for every call. *)
  let visits=ref 0 in
  let module G=Robdds.Count_nodes.Make(struct
    type t=int type key=int
    let key v=if v=0 then None else Some v
    let children v=incr visits; v-1,v-1
  end) in
  assert(G.count_nodes 10000=10000 && !visits=10000);
  assert(G.count_nodes 10000=10000 && !visits=20000)
