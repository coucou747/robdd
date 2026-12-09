module V = struct
  type t = int
  let compare a b = Int.compare b a
  let equal = Int.equal
  let pp = Format.pp_print_int
  let index = Fun.id
end

module Check (B : Robdds.Intf.S with type var=int) = struct
  open B
  let bit value i=value land (1 lsl i)<>0
  let x=asserttrue
  let left=(x 0 ||| x 5) &&& (not' (x 1) ||| x 3)
  let right=(x 2 ||| not' (x 4)) &&& (x 1 ||| not' (x 5))
  let wide i=(x i &&& left) ||| (not' (x i) &&& right)

  let check ?(width=6) set moves a b result =
    let remaining=List.filter(fun i->VarsSet.mem i set)(List.init 11 Fun.id) in
    let change_from i=Option.value ~default:i (VarsMap.find_opt i moves) in
    let rec oracle valuation assignment = function
      | []->
        let value i=if VarsSet.mem i set then bit assignment i else bit valuation (change_from i) in
        fetch value a && fetch value b
      | i::rest->oracle valuation assignment rest || oracle valuation (assignment lor (1 lsl i)) rest in
    let width=max width (1+List.fold_left max 0 (VarsSet.elements set @
      List.concat_map(fun (a,b)->[a;b])(VarsMap.bindings moves))) in
    for valuation=0 to (1 lsl width)-1 do
      assert(fetch (bit valuation) result=oracle valuation 0 remaining)
    done

  let run () =
    for mask=0 to 63 do
      let set=VarsSet.from_list (List.filter (bit mask) [0;1;2;3;4;5]) in
      let moves=VarsMap.from_list (List.filter_map(fun i->
        if bit mask i=bit mask (i+1) then None
        else if bit mask i then Some(i+1,i) else Some(i,i+1))[0;2;4]) in
      List.iter(fun (a,b)->
        let projected=and_exists set a b and flipped=and_exists_flip set moves a b in
        assert(equals projected (and_exists set b a));
        assert(equals flipped (and_exists_flip set moves b a));
        check set VarsMap.empty a b projected;
        check set moves a b flipped)
        [left,right;not' left,right;left,not' left;t,right;f,left]
    done;
    List.iter(fun i->
      let a=wide i and set=VarsSet.from_list [0;i] and moves=VarsMap.from_list [1,0] in
      List.iter(fun (a,b)->
        check ~width:11 set VarsMap.empty a b (and_exists set a b);
        check ~width:11 set moves a b (and_exists_flip set moves a b);
        let conjunction=a &&& b in
        check ~width:11 VarsSet.empty VarsMap.empty a b conjunction;
        assert(equals conjunction (b &&& a)))
        [a,left;left,a;a,wide (max 6 (i-1))])
      [5;6;7;8;9;10];
    let set=VarsSet.from_list [0;2;3;4;5] and moves=VarsMap.from_list [1,8] in
    check set moves (x 1) t (and_exists_flip set moves (x 1) t);
    match and_exists_flip VarsSet.empty (VarsMap.from_list [1,0]) (x 1) (x 0) with
    | exception Invalid_argument _ -> ()
    | _ -> assert false
end

let test_table_count () =
  let module B=Robdds.Table.Make(V) in
  let open B in
  let leaf=asserttrue 3 ||| asserttrue 1 in
  let root=asserttrue 9 &&& leaf in
  let vars=[1;3;7;9;14] in
  assert(count vars root=12);
  assert(count (List.rev vars) (not' root)=20);
  assert(count (15::vars) root=24);
  assert(count [1;3;9] root=3);
  assert(count [1;1;3;9;9] root=12);
  assert(try ignore(count [3;9] root);false with Not_found->true);
  assert(count vars root=12);
  assert(count vars leaf=24 && count [1;3] leaf=3);
  assert(count_exact vars root="12");
  assert(count (List.init (Sys.int_size+3) Fun.id) (not' root)=0)

let test_table_conj () =
  let module B=Robdds.Table.Make(V) in
  let open B in
  let x=asserttrue in
  let a=x 16 ||| x 1 and b=assertfalse 9 ||| x 4 and c=x 16 ||| x 7 in
  let check operands =
    let expected=List.fold_left (&&&) t operands in
    assert(equals (conj operands) expected);
    assert(equals (conj (List.rev operands)) expected) in
  List.iter check [[t];[a;b];[t;t;t];[x 0;assertfalse 0;x 3];
                   [a;x 0;b;c;assertfalse 1;t;a];[a;b;not' a;c];
                   [a;b;f;c];List.init 80 (fun i->x (85-i))];
  assert(try ignore(conj []);false with Invalid_argument _->true)

let () =
  let workers=int_of_string Sys.argv.(1) in
  let module Native=Robdds.C68MT.Make(struct let workers=workers let segments=16 end)(V) in
  let module N=Check(Native) in
  let module Table=Check(Robdds.Table.Make(V)) in
  N.run ();
  if workers=1 then begin Table.run ();test_table_count ();test_table_conj () end;
  let open Native in
  let snapshot op =
    let open Robdds.C68MT in
    Array.fold_left(fun (hits,misses,entries) segment->
      let c=segment.caches.(op) in
      Int64.add hits (Int64.add c.hits_new c.hits_old),Int64.add misses c.misses,
      Int64.add entries (Int64.add c.new_entries c.old_entries))
      (0L,0L,0L) (stats ()).segments in
  let quant=VarsSet.singleton 0 and moves=VarsMap.from_list [1,0] in
  let leaf=N.left in
  List.iter(fun (kind,apply)->
    let cheap=List.map N.wide [6;7;8;9] and high=N.wide 10 in
    Robdds.C68MT.collect ();
    let before=snapshot kind in
    let contexts ()=Array.map (fun (c:Robdds.C68MT.context_stats)->c.comparisons)
      (Robdds.C68MT.stats ()).context_stats in
    let prepared=contexts () in
    List.iter(fun a->ignore(apply a leaf);ignore(apply leaf a))(N.right::cheap);
    assert(snapshot kind=before);
    assert(contexts ()=prepared);
    let check_cached a b =
      let first=apply a b in
      let hits,_,entries=snapshot kind in
      let second=apply b a in
      let hits_after,_,_=snapshot kind in
      assert(equals first second && entries>0L && hits_after>hits) in
    check_cached high leaf;
    check_cached (List.hd cheap) (List.hd (List.rev cheap)))
    [0,(&&&);1,and_exists quant;3,and_exists_flip quant moves];
  assert(Option.is_some(and_exists_bounded ~work:1 quant N.left N.right));
  print_endline "Low-word truth and cache boundaries verified"
