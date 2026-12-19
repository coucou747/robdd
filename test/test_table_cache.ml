module V = struct
  type t = int
  let compare a b=Int.compare b a
  let equal=Int.equal
  let pp=Format.pp_print_int
  let index=Fun.id
end

module Fixture () = struct
  module B=Robdds.Table.Make(V)
  open B

  let stats operation field=List.assoc field (List.assoc operation (statistics ()))
  let x=asserttrue
  let ite i high low=(x i &&& high) ||| (not' (x i) &&& low)
  let wrap a high low=ite 8 (ite 7 a high) (ite 7 a low)
  let a ()=x 6 ||| x 0
  let b ()=x 6 ||| x 1
  let operands a b=wrap a (x 2) (x 3),wrap b (x 3) (x 2)
  let quantify i=VarsSet.from_list [4;i]
end

let test_admission_and_rotation () =
  let module F=Fixture () in
  let open F in
  let open B in
  let stats=stats "and_exists" in
  let a=a () and b=b () in
  let qa=quantify 20 in
  let result=and_exists qa a b in
  assert (stats "admissions">0);
  assert (equals result (and_exists qa b a));
  assert (stats "current_hits"=1);
  (* Absent higher axes must no longer create distinct contexts. *)
  let hits=stats "current_hits" in
  assert (equals result (and_exists (quantify 21) a b));
  assert (stats "current_hits"=hits+1);
  let aa,bb=operands a b in
  let combined=and_exists qa aa bb in
  let hits=stats "current_hits" in
  assert (equals combined (and_exists (quantify 25) aa bb));
  assert (stats "current_hits"=hits+1);
  (* A different higher quantification still shares the recursive suffix. *)
  let high_a=ite 30 aa a and high_b=ite 30 bb b in
  let first=and_exists (VarsSet.from_list [30;4]) high_a high_b in
  let hits=stats "current_hits" in
  let second=and_exists (VarsSet.singleton 4) high_a high_b in
  assert (equals first (remove_variables (VarsSet.singleton 30) second));
  assert (stats "current_hits">hits);
  assert (not(equals result (and_exists (VarsSet.singleton 6) a b)));
  let many=and_exists_many qa aa [|bb;a;b;t;f|] in
  Array.iteri(fun i source->assert(equals many.(i) (and_exists qa aa source))) [|bb;a;b;t;f|];
  (* Fill a generation using distinct actual operand pairs. *)
  let i=ref 100 in
  while stats "rotations"=0 && !i<33000 do
    let axis=x !i in
    assert(equals a (and_exists (VarsSet.singleton !i) a axis));incr i
  done;
  assert (stats "rotations"=1);
  let hits=stats "previous_hits" in
  assert(equals result (and_exists qa a b));
  assert(stats "previous_hits"=hits+1);
  with_budget ~memory:(2 lsl 30) ~check:ignore (fun()->
    for _=1 to 2048 do assert(equals result (and_exists qa a b)) done;
    while stats "generation_capacity"=32768 && !i<66000 do
      let axis=x !i in
      assert(equals a (and_exists (VarsSet.singleton !i) a axis));incr i
    done;
    assert(stats "generation_capacity">32768))

let test_cache_contexts () =
  let module F=Fixture () in
  let open F in
  let open B in
  let a=a () and b=b () in
  let aa,bb=operands a b in
  let result=a &&& b in
  ignore (aa &&& bb);
  assert (stats "and" "admissions">0);
  let hits=stats "and" "current_hits" in
  assert (equals result (b &&& a));
  assert (stats "and" "current_hits"=hits+1);
  let quant=VarsSet.from_list [0;2;3] and moves=VarsMap.singleton 1 0 in
  let result=and_exists_flip quant moves a b in
  ignore (and_exists_flip quant moves aa bb);
  let hits=stats "and_exists_flip" "current_hits" in
  assert (equals result (and_exists_flip quant moves b a));
  assert (stats "and_exists_flip" "current_hits"=hits+1);
  let other=and_exists_flip quant (VarsMap.singleton 1 2) a b in
  assert (equals result (x 6 ||| x 0));
  assert (equals other (x 6 ||| x 2));
  assert (stats "and_exists_flip" "current_hits"=hits+1);
  let quant=VarsSet.add 1 quant in
  assert (equals t (and_exists_flip quant moves a b));
  assert (stats "and_exists_flip" "current_hits"=hits+1);
  let complemented=and_exists_flip quant moves (not' a) b in
  assert (equals complemented (not' (x 6)))

let test_shared_boolean_cache () =
  let module F=Fixture () in
  let open F in
  let open B in
  let a=a () and b=b () in
  let union=a ||| b in
  let hits=stats "and" "current_hits" in
  assert(equals (not' union) (not' b &&& not' a));
  assert(stats "and" "current_hits"=hits+1);
  let conjunction=a &&& b in
  Gc.full_major ();
  let hits=stats "and" "current_hits" in
  assert(equals (not' conjunction) (not' a ||| not' b));
  assert(stats "and" "current_hits"=hits+1)

let test_weak_values () =
  let module F=Fixture () in
  let open F in
  let open B in
  let a=a () and b=b () and q=quantify 20 in
  let populate () =
    let aa,bb=operands a b in
    ignore (and_exists q aa bb) in
  populate ();
  assert (stats "and_exists" "admissions">0);
  Gc.full_major ();
  Gc.full_major ();
  let misses=stats "and_exists" "misses" in
  let result=and_exists q a b in
  assert (stats "and_exists" "misses"=misses+1);
  assert (equals result (x 6 ||| (x 0 &&& x 1)))

let test_numeric_keys () =
  let module F=Fixture () in
  let open F in
  let open B in
  let q=quantify 20 in
  let populate () =
    let a=a () and b=b () in
    let aa,bb=operands a b in
    let roots=Weak.create 2 in
    Weak.set roots 0 (Some a);
    Weak.set roots 1 (Some b);
    ignore (and_exists q aa bb);
    roots,and_exists q a b in
  let roots,result=populate () in
  assert (stats "and_exists" "admissions">0);
  Gc.full_major ();
  Gc.full_major ();
  assert (not (Weak.check roots 0) && not (Weak.check roots 1));
  assert (equals result (x 6 ||| (x 0 &&& x 1)))

let test_memo_limit_and_deadline () =
  let module F=Fixture () in
  let open F in
  let open B in
  let rec truth i bits =
    if i<0 then if bits=0 then f else t else
    let width=1 lsl i in
    ite i (truth (i-1) (bits lsr width)) (truth (i-1) (bits land ((1 lsl width)-1))) in
  let rec tree i stop offset =
    if i<stop then truth 3 ((offset*40503) land 65535)
    else ite i (tree (i-1) stop (2*offset+1)) (tree (i-1) stop (2*offset)) in
  let left=tree 17 10 0 and right=tree 28 18 1024 in
  let project=and_exists_flip (VarsSet.from_list [0;1;2;3;4]) (VarsMap.singleton 5 4) in
  let exception Deadline in
  let checks=ref 0 in
  let check ()=incr checks;if !checks=2 then raise Deadline in
  (match with_budget ~memory:(2 lsl 30) ~check (fun () -> project left right) with
   | exception Deadline -> ()
   | _ -> assert false);
  let result=project left right in
  assert (stats "and_exists_flip" "max_memo_entries"=500000);
  assert (stats "and_exists_flip" "memo_rotations">0);
  let adaptive=with_budget ~memory:(2 lsl 30) ~check:ignore (fun()->
    and_exists_flip (VarsSet.from_list [0;1;2;3;4]) (VarsMap.singleton 5 3) left right) in
  assert(equals adaptive (rename_variables (VarsMap.singleton 4 3) result));
  assert(stats "and_exists_flip" "memo_growths">0);
  assert(stats "and_exists_flip" "max_memo_entries">500000);
  (* Many distinct leaf pairs, but disjoint low-bit supports. This
     exercises memo growth without building a huge result graph. *)
  let rec disjoint_tree sign i stop offset =
    if i<stop then truth 3 ((offset*40503) land 65535) &&& assertvar 4 sign
    else ite i (disjoint_tree sign (i-1) stop (2*offset+1))
      (disjoint_tree sign (i-1) stop (2*offset)) in
  let dl=disjoint_tree false 17 10 0 and dr=disjoint_tree true 28 18 1024 in
  let conjunction=with_budget ~memory:(2 lsl 30) ~check:ignore (fun()->dl &&& dr) in
  assert(equals conjunction f);
  assert(stats "and" "memo_growths">0);
  assert(stats "and" "max_memo_entries">500000);
  for n=0 to 1000 do
    let value i=(n*73939133) land (1 lsl i)<>0 in
    let rec exists bits =
      bits<16 &&
        let input i=if i<4 then bits land (1 lsl i)<>0 else value i in
        (fetch input left && fetch input right) || exists (bits+1) in
    assert (fetch value result=exists 0)
  done

let test_unchanged_suffix () =
  let module F=Fixture () in
  let open F in
  let open B in
  let suffix=(x 12 &&& x 2) ||| (x 9 &&& not'(x 1)) in
  let root=ite 30 suffix (not' suffix) in
  let quant=VarsSet.singleton 30 in
  let before=stats "and_exists" "suffix_reuses" in
  assert(equals suffix (and_exists quant root (x 30)));
  assert(stats "and_exists" "suffix_reuses">before);
  let paired=ite 31 (x 30 &&& suffix) (x 30 &&& not' suffix) in
  let renamed=and_exists_flip quant (VarsMap.singleton 31 29) paired t in
  assert(equals renamed (ite 29 suffix (not' suffix)));
  assert(stats "and_exists_flip" "suffix_reuses">0);
  assert(equals (suffix &&& x 10)
    (and_exists (VarsSet.singleton 40) suffix (x 10)));
  assert(stats "and_exists" "suffix_conjunctions">0)

let test_fused_assignment () =
  let module F=Fixture () in
  let open F in
  let open B in
  let random=Random.State.make [|81|] in
  let axes=[|0;2;5;7;9;14;21|] in
  let rec formula depth=
    if depth=0 then x axes.(Random.State.int random (Array.length axes))
    else match Random.State.int random 3 with
      | 0->not'(formula(depth-1))
      | 1->formula(depth-1) &&& formula(depth-1)
      | _->formula(depth-1) ||| formula(depth-1) in
  let roots=t::f::List.init 20(fun _->formula 4) in
  List.iter(fun (quantified,fixed)->
    let vars=VarsSet.from_list quantified in
    List.iter(fun a->List.iter(fun b->
      let assigned=conj(List.map(fun(v,value)->assertvar v value)fixed) in
      let expected=assigned &&& and_exists vars a b in
      assert(equals expected (and_exists_assign vars a b assigned));
      let opposite=conj(List.map(fun(v,value)->assertvar v (not value))fixed) in
      assert(equals (opposite &&& and_exists vars a b) (and_exists_assign vars a b opposite)))roots)roots)
    [[0;2;5;7;14;30],[0,true;5,false;7,true;30,false];
     [6;9;12;21;25],[6,false;12,true;25,true];
     [0;2;14;21],[14,false];
     [1;7;10],[1,false;7,true;10,false]];
  let vars=VarsSet.from_list [1;7] in
  let a=x 7 ||| x 9 and b=x 2 ||| x 1 in
  List.iter(fun assigned->
    assert(equals (assigned &&& and_exists vars a b) (and_exists_assign vars a b assigned)))
    [t;f;x 12;x 1 ||| x 7];
  assert(stats "and_exists_assign" "calls">0)

let test_fresh_assignment () =
  let module F=Fixture () in
  let open F in
  let open B in
  let random=Random.State.make [|134|] in
  let axes=[|0;2;5;7;9;14;21;33|] in
  let rec formula depth=
    if depth=0 then x axes.(Random.State.int random (Array.length axes))
    else match Random.State.int random 3 with
      | 0->not'(formula(depth-1))
      | 1->formula(depth-1) &&& formula(depth-1)
      | _->formula(depth-1) ||| formula(depth-1) in
  let roots=t::f::List.init 12(fun _->formula 4) in
  List.iter(fun (quantified,fixed)->
    let vars=VarsSet.from_list quantified in
    let assigned=conj(List.map(fun(v,value)->assertvar v value)fixed) in
    List.iter(fun a->List.iter(fun b->
      let image=assigned &&& and_exists vars a b in
      List.iter(fun known->
        assert(equals (image &&& not' known)
          (and_exists_assign_except vars a b assigned known))) (image::roots))roots)roots)
    [[0;2;5;7;14;30],[0,true;2,false;5,false;7,true;14,true;30,false];
     [6;9;12;21;25],[6,false;9,true;12,true;21,false;25,true];
     [0;2;14;21],[14,false];
     [1;7;10],[1,false;7,true;10,false];
     [0;2],[0,false;2,true]];
  assert(stats "and_exists_assign_except" "calls">0)

let test_restriction () =
  let module F=Fixture () in
  let open F in
  let open B in
  let roots=[t;f;x 1;x 7;not'(x 5 &&& x 14);ite 21 (x 1 ||| x 7) (x 5 &&& x 14)] in
  List.iter(fun fixed->
    let restrict=restrict_constants fixed in
    let vars=VarsSet.from_list(List.map fst fixed) in
    let cube=match fixed with []->t|_->conj(List.map(fun(v,value)->assertvar v value)fixed) in
    List.iter(fun root->assert(equals (restrict root) (and_exists vars root cube)))roots)
    [[];[1,true;5,false];[7,true;14,false;27,true];[1,false;7,true;21,false]];
  let sub=ite 21 (x 1 ||| x 14) (x 2 &&& x 13) in
  let root=ite 30 sub (not' sub) in
  let restrict=restrict_constants [1,false] in
  let local_hits=stats "restrict_constants" "local_hits" in
  let result=restrict root in
  assert(stats "restrict_constants" "local_hits">local_hits);
  let hits=stats "restrict_constants" "current_hits" in
  assert(equals (not' result) (restrict (not' root)));
  assert(stats "restrict_constants" "current_hits"=hits+1);
  assert(equals result (restrict_constants [1,false;40,true] root));
  assert(stats "restrict_constants" "current_hits"=hits+2)

let test_projection_memory_fallback () =
  let module F=Fixture () in
  let open F in
  let open B in
  let rec truth i bits =
    if i<0 then if bits=0 then f else t else
    let width=1 lsl i in
    ite i (truth (i-1) (bits lsr width)) (truth (i-1) (bits land ((1 lsl width)-1))) in
  let rec tree i stop offset =
    if i<stop then truth 3 ((offset*40503) land 65535)
    else ite i (tree (i-1) stop (2*offset+1)) (tree (i-1) stop (2*offset)) in
  let left=tree 15 10 0 and right=tree 22 16 1024 in
  let vars=VarsSet.from_list [1;12;25] in
  let assigned=conj[asserttrue 1;assertfalse 12;asserttrue 25] in
  let expected=assigned &&& and_exists vars left right in
  assert(not(equals expected f));
  let memory=512*1024*1024 in
  let raised=ref false and inject=ref false in
  let memory_used ()=if !inject then begin inject:=false;memory/100*86 end else 0 in
  let check_operation ()=
    if not !raised then begin raised:=true;inject:=true;Unix.sleepf 0.25 end in
  let actual=with_budget ~memory ~memory_used ~check:ignore (fun()->
    with_operation_check ~check:check_operation (fun()->and_exists_assign vars left right assigned)) in
  assert(equals actual expected);
  assert(stats "and_exists_assign" "fallbacks"=1);
  assert(stats "fixed_insert" "calls"=1);
  assert(List.assoc "projection_retries" (memory_statistics ())=1);
  raised:=false;
  let known=x 9 &&& x 17 in
  let fresh=with_budget ~memory ~memory_used ~check:ignore (fun()->
    with_operation_check ~check:check_operation (fun()->
      and_exists_assign_except vars left right assigned known)) in
  assert(equals fresh (expected &&& not' known));
  assert(stats "and_exists_assign_except" "fallbacks"=1)

let test_resident_budget () =
  let module F=Fixture () in
  let open F.B in
  let memory=512*1024*1024 and resident=ref 0 in
  let entered=ref false in
  (match with_budget ~memory ~memory_used:(fun()-> !resident) ~check:ignore (fun()->
     entered:=true;
     resident:=memory/100*95;
     Unix.sleepf 0.25;
     checkpoint ()) with
   | exception Out_of_memory->assert !entered
   | _->assert false);
  assert(List.assoc "peak_resident_bytes" (memory_statistics ())>=memory/100*95)

let test_memory_hysteresis () =
  let module F=Fixture () in
  let open F.B in
  let retained=Array.init 250000 ref in
  let live=(Gc.stat()).live_words*(Sys.word_size/8) in
  let memory=(live/73)*100 in
  with_budget ~memory ~check:ignore (fun()->
    let collections ()=List.assoc "major_collections" (memory_statistics ()) in
    let before=collections () in
    assert(before<=1);
    for _=1 to 2 do
      Unix.sleepf 1.05;
      checkpoint ()
    done;
    assert(collections ()=before);
    assert(List.assoc "gc_pressure_skips" (memory_statistics ())>0));
  assert(!((Sys.opaque_identity retained).(249999))=249999)

let test_memory_limit () =
  let module F=Fixture () in
  let open F.B in
  let allocations=Array.init 20000 ref in
  (match with_budget ~memory:65536 ~check:ignore (fun () -> ()) with
   | exception Out_of_memory -> ()
   | _ -> assert false);
  assert (List.assoc "major_collections" (memory_statistics ())=1);
  assert (!((Sys.opaque_identity allocations).(19999))=19999)

let () =
  test_admission_and_rotation ();
  test_cache_contexts ();
  test_shared_boolean_cache ();
  test_weak_values ();
  test_numeric_keys ();
  test_memo_limit_and_deadline ();
  test_unchanged_suffix ();
  test_fused_assignment ();
  test_fresh_assignment ();
  test_restriction ();
  test_projection_memory_fallback ();
  test_resident_budget ();
  test_memory_hysteresis ();
  test_memory_limit ()
