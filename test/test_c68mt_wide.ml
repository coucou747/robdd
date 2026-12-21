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
  List.iter(fun selected->
    let set=B.VarsSet.from_list selected in
    let sources=[|B.t;B.f;root;B.not' root;B.asserttrue 32767;root|] in
    let context_before=(Robdds.C68MT.stats()).context_stats.(0).comparisons in
    let before=Robdds.C_stats.external_calls() in
    let results=B.and_exists_many set root sources in
    assert(Robdds.C_stats.external_calls()-before=1);
    let context_after=(Robdds.C68MT.stats()).context_stats.(0).comparisons in
    assert(Int64.sub context_after context_before=(if selected=[] then 0L else 1L));
    Array.iteri(fun i result->assert(B.equals result (B.and_exists set root sources.(i))))results;
    assert(B.and_exists_many set root [||]=[||])
  )[[];[0];[32767;65535];vars];
  let leaf=B.asserttrue 65535 in
  let context_before=(Robdds.C68MT.stats()).context_stats.(0).comparisons in
  let leaf_results=B.and_exists_many (B.VarsSet.singleton 65535) leaf [|B.t;B.f;leaf|] in
  assert((Robdds.C68MT.stats()).context_stats.(0).comparisons=context_before);
  assert(B.equals leaf_results.(0) B.t && B.equals leaf_results.(1) B.f && B.equals leaf_results.(2) B.t);
  let small=B.(asserttrue 65527 ||| asserttrue 65528) in
  let set=B.VarsSet.singleton 65528 in
  let sources=[|B.t;B.f;B.not' small;B.assertfalse 65535;small|] in
  let batch=B.and_exists_many set small sources in
  Array.iteri(fun i result->assert(B.equals result (B.and_exists set small sources.(i))))batch;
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
let closures () =
  let root=B.((asserttrue 0 &&& asserttrue 65535) ||| (assertfalse 0 &&& asserttrue 65534)) in
  let run root= B.close_below ~level:5 ~close:(fun ~check suffix->check();suffix) root in
  List.iter(fun root->match run root with
    | Some(result,calls,_)->assert(B.equals result root);assert(calls>0)
    | None->assert false)[root;B.not' root;B.t];
  let prefix=B.((asserttrue 0 &&& asserttrue 1) ||| (assertfalse 0 &&& asserttrue 2)) in
  let shared=B.(prefix &&& asserttrue 65535) in
  (match B.close_below ~level:5 ~close:(fun ~check suffix->
    check();Gc.full_major();Robdds.C68MT.collect();
    assert(B.intersects suffix B.t);
    B.remove_variables(B.VarsSet.singleton 65535)suffix)shared with
   | Some(result,1,hits)->assert(hits>0 && B.equals result prefix)
   | _->assert false);
  assert(B.close_below ~level:5 ~close:(fun ~check:_ _->B.asserttrue 0)root=None);
  let exception Cancel in
  assert(try B.with_operation_check ~check:(fun()->raise Cancel)(fun()->ignore(run root));false with Cancel->true);
  assert(Option.is_some(run root));
  assert(try ignore(B.close_below ~level:5 ~close:(fun ~check:_ _->raise Cancel)root);false with Cancel->true);
  (match B.close_below ~level:5 ~close:(fun ~check:_ _->assert false)B.f with
   | Some(result,0,0)->assert(B.equals result B.f) | _->assert false)
let transfers () =
  let input=B.(asserttrue 3 ||| assertfalse 65535) in
  let reference=S.(asserttrue 3 ||| assertfalse 65535) in
  let mapping=[3,0;65535,65534] and zeros=[2;32767;65535] in
  let published=ref [] in
  let batch=B.rename_with_zeros_many ~on_root:(fun i _->published:=i:: !published)
    ~mapping ~zeros [input;B.not' input;B.t;B.f;input] in
  let expected=S.rename_with_zeros_many ~mapping ~zeros [reference;S.not' reference;S.t;S.f;reference] in
  assert(List.rev !published=[0;1;2;3;4]);
  List.iter2(fun a b->
    for mask=0 to 31 do
      let vars=[0;2;32767;65534;65535] in
      let get v=let rec loop i=function []->false|x::xs->if v=x then mask land(1 lsl i)<>0 else loop(i+1)xs in loop 0 vars in
      assert(B.fetch get a=S.fetch get b)
    done)batch expected;
  assert(invalid(fun()->ignore(B.rename_with_zeros ~mapping:[] ~zeros:[] input)));
  assert(invalid(fun()->ignore(B.rename_with_zeros ~mapping ~zeros:[0]input)));
  assert(invalid(fun()->ignore(B.rename_with_zeros ~mapping:[3,65535;65535,0] ~zeros:[]input)));
  let exception Cancel in
  assert(try ignore(B.rename_with_zeros_many ~on_root:(fun _ _->raise Cancel) ~mapping ~zeros [input]);false with Cancel->true);
  let before=Robdds.C_stats.node_calls() in
  ignore(B.rename_with_zeros ~mapping ~zeros input);
  let single=Robdds.C_stats.node_calls()-before in
  let before=Robdds.C_stats.node_calls() in
  ignore(B.rename_with_zeros_many ~mapping ~zeros [input;input]);
  assert(single>0 && Robdds.C_stats.node_calls()-before=single);
  Robdds.C68MT.collect();ignore(B.rename_with_zeros ~mapping ~zeros input)
let deep () =
  let vars=List.init 65536 Fun.id in
  let root=B.conj(List.map B.asserttrue vars) in

  assert(B.intersects root root);
  assert(not(B.intersects root B.(assertfalse 65535)));
  (match B.close_below ~level:5 ~close:(fun ~check suffix->check();suffix)root with
   | Some(result,_,_)->assert(B.equals result root) | None->assert false);
  assert(B.count_nodes root=65530);
  assert(B.count vars root=1);
  assert(B.count_exact vars root="1");
  let zero_point=B.rename_with_zeros ~mapping:[] ~zeros:vars B.t in
  assert(B.count_exact vars zero_point="1");
  assert(B.fetch (fun _->false) zero_point);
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
  let all=B.VarsSet.from_list vars in
  assert(B.equals (B.and_exists_assign all root B.t root) root);
  assert(B.equals (B.and_exists_assign_except all root B.t root root) B.f);
  let exception Cancel in
  let ticks=ref 0 in
  (match B.with_operation_check ~check:(fun()->incr ticks;if !ticks=64 then raise Cancel)
     (fun()->B.and_exists_assign all root B.t root) with
   | _->assert false | exception Cancel->());
  assert(B.equals (B.and_exists_assign all root B.t root)root);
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
let fused_assignments () =
  let random=Random.State.make [|682;65536|] in
  let variables=[|0;32767;65279;65527;65528;65530;65534;65535|] in
  let make_formula ()=
    let terms=List.init 5(fun _->
      let bindings=Array.to_list variables |> List.filter_map(fun v->
        match Random.State.int random 3 with 0->None | n->Some(v,n=1)) in
      let a=List.fold_left(fun root (v,b)->B.(root &&& assertvar v b))B.t bindings in
      let b=List.fold_left(fun root (v,b)->S.(root &&& assertvar v b))S.t bindings in a,b) in
    List.fold_left(fun(a,b)(x,y)->B.(a ||| x),S.(b ||| y))(B.f,S.f)terms in
  for case=0 to 59 do
    let a,sa=make_formula() and b,sb=make_formula() and known,sknown=make_formula() in
    let selected=Array.to_list variables |> List.filter(fun _->Random.State.bool random) in
    let bindings=List.filter_map(fun v->if case mod 3=0 && Random.State.bool random then None else Some(v,Random.State.bool random))selected in
    let assigned=List.fold_left(fun r(v,b)->B.(r &&& assertvar v b))B.t bindings in
    let sassigned=List.fold_left(fun r(v,b)->S.(r &&& assertvar v b))S.t bindings in
    let set=B.VarsSet.from_list selected and sset=S.VarsSet.from_list selected in
    let check actual expected =
      assert(B.count_exact(Array.to_list variables)actual=S.count_exact(Array.to_list variables)expected);
      for mask=0 to 255 do
        let get v=let found=ref false in Array.iteri(fun i x->if x=v then found:=mask land(1 lsl i)<>0)variables;!found in
        assert(B.fetch get actual=S.fetch get expected)
      done in
    check (B.and_exists_assign set a b assigned) (S.and_exists_assign sset sa sb sassigned);
    check (B.and_exists_assign_except set a b assigned known) (S.and_exists_assign_except sset sa sb sassigned sknown);
    check (B.and_exists_assign_except set a b B.(assigned ||| known) known)
      (S.and_exists_assign_except sset sa sb S.(sassigned ||| sknown) sknown)
  done

let deadlines () =
  let root=B.((asserttrue 0 &&& assertfalse 65279) ||| (asserttrue 32767 &&& asserttrue 65535)) in
  let expect_timeout run = match Robdds.C68MT.with_deadline ~seconds:0. run with
    | _->assert false | exception Robdds.C68MT.Deadline_exceeded->() in
  List.iter expect_timeout [
    (fun()->ignore B.(root &&& root));
    (fun()->ignore(B.and_exists(B.VarsSet.singleton 0)root B.t));
    (fun()->ignore(B.and_exists_bounded ~work:100 (B.VarsSet.singleton 0)root B.t));
    (fun()->ignore(B.and_exists_many(B.VarsSet.singleton 0)root[|B.t;root|]));
    (fun()->ignore(B.restrict_constants [0,true]root));
    (fun()->ignore(B.intersects root root));
    (fun()->ignore(B.count_nodes root));
    (fun()->ignore(B.count_exact [0;32767;65279;65535]root));
    (fun()->ignore(B.remove_variables(B.VarsSet.singleton 0)root));
    (fun()->ignore(B.polarity_flip [0]root))];
  Robdds.C68MT.with_deadline ~seconds:10. (fun()->
    expect_timeout(fun()->ignore B.(root &&& root));
    assert(B.equals B.(root &&& root)root));
  expect_timeout(fun()->Robdds.C68MT.with_deadline ~seconds:10. (fun()->ignore B.(root &&& root)));
  expect_timeout(fun()->
    let independent=Domain.spawn(fun()->assert(B.intersects root root)) in
    Domain.join independent;
    ignore B.(root &&& root));
  Robdds.C68MT.collect();
  assert(B.equals B.(root &&& root)root)

let ()=deadlines();sparse();paired_swap();closures();transfers();fused_assignments();deep()
