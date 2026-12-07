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
  let quantify i=VarsSet.singleton i
end

let test_admission_and_rotation () =
  let module F=Fixture () in
  let open F in
  let open B in
  let stats=stats "and_exists" in
  let a=a () and b=b () in
  let qa=quantify 20 in
  let result=and_exists qa a b in
  assert (stats "admissions"=0);
  assert (equals result (and_exists qa b a));
  assert (stats "current_hits"=0);
  let aa,bb=operands a b in
  ignore (and_exists qa aa bb);
  assert (stats "local_hits">0 && stats "admissions">0);
  let hits=stats "current_hits" in
  assert (equals result (and_exists qa b a));
  assert (stats "current_hits"=hits+1);
  (* Quantifying the absent variable changes the cache context while leaving
     the same result live. Fill a generation using distinct contexts. *)
  for i=1 to 32768 do
    ignore (and_exists (quantify (20+i)) aa bb)
  done;
  assert (stats "rotations"=1);
  assert (stats "current_entries"<=32768 && stats "previous_entries"=32768);
  let hits=stats "previous_hits" and promotions=stats "promotions" in
  assert (equals result (and_exists qa a b));
  assert (stats "previous_hits"=hits+1 && stats "promotions"=promotions+1);
  let hits=stats "current_hits" in
  assert (equals result (and_exists qa a b));
  assert (stats "current_hits"=hits+1);
  for i=32769 to 65535 do
    ignore (and_exists (quantify (20+i)) aa bb)
  done;
  assert (stats "rotations"=2);
  assert (stats "current_entries"<=32768 && stats "previous_entries"<=32768);
  let misses=stats "misses" in
  assert (equals result (and_exists (quantify 21) a b));
  assert (stats "misses"=misses+1)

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
  for n=0 to 1000 do
    let value i=(n*73939133) land (1 lsl i)<>0 in
    let rec exists bits =
      bits<16 &&
        let input i=if i<4 then bits land (1 lsl i)<>0 else value i in
        (fetch input left && fetch input right) || exists (bits+1) in
    assert (fetch value result=exists 0)
  done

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
  test_weak_values ();
  test_numeric_keys ();
  test_memo_limit_and_deadline ();
  test_memory_limit ()
