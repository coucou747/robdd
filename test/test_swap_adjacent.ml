module V = struct
  type t=int
  let compare a b=Int.compare b a
  let equal=Int.equal
  let index v=v
  let pp=Format.pp_print_int
end
module Test(B:Robdds.Intf.S with type var=int) = struct
  let () =
    let open B in
    let vars=[0;1;4;5;6;7;254;255] in
    let map=VarsMap.from_list (List.map (fun v->v,v lxor 1) vars) in
    let root=(asserttrue 255 &&& assertfalse 254 &&& asserttrue 7) |||
      (assertfalse 255 &&& asserttrue 6 &&& assertfalse 5) |||
      (asserttrue 4 &&& assertfalse 1 &&& asserttrue 0) in
    List.iter (fun root ->
      let result=swap_adjacent map root in
      assert (equals root (swap_adjacent map result));
      let reference=ref f in
      for mask=0 to 255 do
        let get v=let rec find i=function []->false | x::xs->if x=v then mask land (1 lsl i)<>0 else find (i+1) xs in find 0 vars in
        let expected=fetch (fun v->get (v lxor 1)) root in
        assert (fetch get result=expected);
        if expected then reference:= !reference ||| conj (List.map (fun v->assertvar v (get v)) vars)
      done;
      assert (equals result !reference)) [root;not' root;t;f;asserttrue 0;assertfalse 6;asserttrue 254];
    assert (equals (swap_adjacent VarsMap.empty (asserttrue 0 &&& assertfalse 0)) f);
    assert (try ignore (swap_adjacent (VarsMap.singleton 0 1) (asserttrue 0)); false with Invalid_argument _->true);
    assert (try ignore (swap_adjacent VarsMap.empty (asserttrue 0)); false with Invalid_argument _->true)
end
module Plain=Test(Robdds.Plain.Make(V))
module Complemented=Test(Robdds.Complemented.Make(V))
module Table=Test(Robdds.Table.Make(V))
module C=Test(Robdds.C_simple.Make(V))
module C68=Test(Robdds.C68.Make(V))
module MT=Robdds.C68MT.Make(struct let workers=4 let segments=16 end)(V)
module C68MT=Test(MT)
let () =
  let open MT in
  assert (try ignore (swap_adjacent (VarsMap.from_list [0,4;4,0]) (asserttrue 0)); false with Invalid_argument _->true);
  print_endline "swap_adjacent: exhaustive semantics, DNF reference, involution and validation passed"
