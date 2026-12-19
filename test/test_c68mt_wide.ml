module V = struct
  type t=int
  let compare=Int.compare
  let equal=Int.equal
  let pp=Format.pp_print_int
  let index i=65535-i
end
module B=Robdds.C68MT.Make(struct let workers=4 let segments=16 end)(V)
module S=Robdds.Table.Make(V)
let invalid f=try f (); false with Invalid_argument _ -> true
let sparse () =
  let vars=[0;1;32767;32768;65279;65280;65534;65535] in
  let root=B.((asserttrue 0 &&& assertfalse 65279) ||| (asserttrue 32767 &&& asserttrue 65535)) in
  let refroot=S.((asserttrue 0 &&& assertfalse 65279) ||| (asserttrue 32767 &&& asserttrue 65535)) in
  let check a b =
    assert(B.count vars a=S.count vars b);
    assert(B.count_exact vars a=S.count_exact vars b);
    for mask=0 to 255 do
      let get v=let rec loop i=function []->false | h::t->if v=h then mask land (1 lsl i)<>0 else loop (i+1)t in loop 0 vars in
      assert(B.fetch get a=S.fetch get b)
    done
  in
  List.iter(fun other->
    let before=Robdds.C68MT.stats() in
    let answer=B.intersects root other in
    let after=Robdds.C68MT.stats() in
    let makes s=Array.fold_left(fun n (x:Robdds.C68MT.segment_stats)->Int64.add n x.make_calls) 0L s.Robdds.C68MT.segments in
    assert(makes before=makes after);
    assert(answer=not(B.equals B.f B.(root &&& other)))
  )[B.t;B.f;root;B.not' root;B.asserttrue 32767];
  List.iter(fun fixed->
    check (B.restrict_constants fixed root) (S.restrict_constants fixed refroot);
    check (B.restrict_constants fixed (B.not' root)) (S.restrict_constants fixed (S.not' refroot))
  )[[];[0,true];[0,false];[65535,true];[65279,false;32767,true];[0,false;0,true];[1,true]];
  check root refroot; check (B.not' root) (S.not' refroot);
  List.iter(fun selected->
    check (B.polarity_flip selected root) (S.polarity_flip selected refroot);
    check (B.remove_variables(B.VarsSet.from_list selected)root) (S.remove_variables(S.VarsSet.from_list selected)refroot);
    check B.(and_exists (VarsSet.from_list selected) root (assertfalse 32767))
      S.(and_exists (VarsSet.from_list selected) refroot (assertfalse 32767));
    assert(Option.is_some B.(and_exists_bounded ~work:100000 (VarsSet.from_list selected) root (assertfalse 32767)))
  )[[];[0];[65279];[0;32767;65535]];
  let map=[0,1;32767,32768;65279,65280] in
  check (B.rename_variables(B.VarsMap.from_list map)root) (S.rename_variables(S.VarsMap.from_list map)refroot);
  let pairs=List.concat_map(fun v->[v,v lxor 1;v lxor 1,v])vars in
  let swapped=B.swap_adjacent(B.VarsMap.from_list pairs)root in
  for mask=0 to 255 do
    let get v=v mod 7=mask mod 7 in
    assert(B.fetch get swapped=B.fetch(fun v->get(v lxor 1))root)
  done;
  check B.(and_exists_flip (VarsSet.singleton 1) (VarsMap.singleton 0 1) root t)
    S.(and_exists_flip (VarsSet.singleton 1) (VarsMap.singleton 0 1) refroot t);
  assert(B.equals (B.rename_variables(B.VarsMap.singleton 65535 0)(B.asserttrue 65535)) (B.asserttrue 0));
  assert(B.equals (B.rename_variables(B.VarsMap.singleton 0 65535)(B.asserttrue 0)) (B.asserttrue 65535));
  let p=B.(asserttrue 65280 &&& asserttrue 65535) in
  ignore(B.rename_variables(B.VarsMap.singleton 65280 65279)p);
  assert(invalid(fun()->ignore(B.asserttrue (-1))));
  assert(invalid(fun()->ignore(B.asserttrue 65536)));
  assert(invalid(fun()->ignore(B.rename_variables(B.VarsMap.singleton 0 (-1))root)));
  Robdds.C68MT.collect(); check root refroot;
  assert((Robdds.C68MT.stats()).node_bytes=32L)
let paired_swap () =
  let vars=[0;1;32766;32767] in
  let root=B.((asserttrue 0 &&& assertfalse 1) ||| (asserttrue 32766 &&& assertfalse 32767)) in
  let map=B.VarsMap.from_list(List.map(fun v->v,v lxor 1)vars) in
  List.iter(fun root->
    let swapped=B.swap_adjacent map root in
    for mask=0 to 15 do
      let get v=let rec loop i=function
        | []->false | h::rest->if v=h then mask land (1 lsl i)<>0 else loop (i+1)rest in
        loop 0 vars in
      assert(B.fetch get swapped=B.fetch(fun v->get(v lxor 1))root)
    done;
    assert(B.equals (B.swap_adjacent map swapped)root)
  )[root;B.not' root]
let deep () =
  let vars=List.init 65536 Fun.id in
  let root=B.conj(List.map B.asserttrue vars) in

  assert(B.intersects root root);
  assert(not(B.intersects root B.(assertfalse 65535)));
  assert(B.count_nodes root=65530);
  assert(B.count vars root=1);
  assert(B.count_exact vars root="1");
  let expected=Z.to_string(Z.shift_left Z.one 65536) in
  assert(B.count_exact vars B.t=expected);
  Gc.full_major(); Robdds.C68MT.collect();
  assert(B.count_nodes root=65530);
  assert(B.fetch (fun _->true) root);
  let other=B.(root &&& assertfalse 65535) in assert(B.equals other B.f);
  assert(B.and_exists_bounded ~work:1 (B.VarsSet.singleton 65535) root B.t=None);
  let flipped=B.polarity_flip [0;32767;65535]root in
  assert(B.count_exact vars flipped="1");
  let removed=B.remove_variables(B.VarsSet.from_list [0;32767;65535])root in
  assert(B.count_exact vars removed="8");
  assert(B.count vars removed=8);
  assert(B.equals (B.and_exists(B.VarsSet.from_list [0;32767;65535])root B.t) removed);
  assert(B.equals (B.and_exists(B.VarsSet.from_list vars)root B.t) B.t);
  assert(B.equals (B.restrict_constants(List.map(fun v->v,true)vars)root) B.t);
  assert(B.equals (B.restrict_constants [65535,false]root) B.f);
  assert(B.equals (B.restrict_constants [0,true]root)
    (B.remove_variables(B.VarsSet.singleton 0)root));
  let pairs=List.map(fun v->v,v lxor 1)vars in
  assert(B.equals (B.swap_adjacent(B.VarsMap.from_list pairs)root)root);
  let with_gap=B.remove_variables(B.VarsSet.singleton 65535)root in
  let renamed=B.rename_variables(B.VarsMap.singleton 65534 65535)with_gap in
  assert(B.equals renamed (B.remove_variables(B.VarsSet.singleton 65534)root));
  assert(B.count_exact vars renamed="2");
  assert(B.count vars (B.not' root)= -1);
  print_endline "C68MT: 65,536 variables, 32-byte nodes, sparse operations and deep traversals passed"
let ()=sparse();paired_swap();deep()
