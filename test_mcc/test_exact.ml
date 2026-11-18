module V=struct type t=int let compare a b=Int.compare b a let equal=Int.equal let index x=x let pp=Format.pp_print_int end
module Test(B:Robdds.Intf.S with type var=int)=struct
 let ()=
  let vars=List.init 200 Fun.id in
  assert(B.count_exact vars B.t=Z.to_string(Z.shift_left Z.one 200));
  assert(B.count_exact vars B.f="0");
  let a=B.asserttrue 199 and b=B.asserttrue 80 in
  let formula=B.(a ||| b) in
  assert(B.count_exact vars formula=Z.to_string(Z.mul (Z.of_int 3)(Z.shift_left Z.one 198)));
  assert(B.count_exact vars (B.not' formula)=Z.to_string(Z.shift_left Z.one 198));
  (try ignore(B.count_exact [1;1] B.t);failwith "duplicate accepted" with Invalid_argument _->());
  (try ignore(B.count_exact [1] a);failwith "missing accepted" with Invalid_argument _->());
  (* Complemented children and compact truth-table leaves must remain distinct. *)
  let vars=List.init 8 Fun.id in
  let a=B.asserttrue 7 and b=B.asserttrue 6 and c=B.asserttrue 1 in
  let f=B.((a &&& b) ||| (not' a &&& c)) in
  let total=ref 0 in B.iter(fun _->incr total) vars f;
  assert(B.count_exact vars f=string_of_int !total)
end
module A=Test(Robdds.Plain.Make(V))
module C=Test(Robdds.Complemented.Make(V))
module T=Test(Robdds.Table.Make(V))
module C64=Test(Robdds.C64.Make(V))
module C65=Test(Robdds.C65.Make(V))
module C66=Test(Robdds.C66.Make(V))
module C67=Test(Robdds.C67.Make(V))
module C68=Test(Robdds.C68.Make(V))
module MT=Test(Robdds.C68MT.Make(struct let workers=1 let segments=64 end)(V))
let ()=print_endline "Exact counts across OCaml and native backends passed"

module Native=Robdds.C68MT.Make(struct let workers=1 let segments=64 end)(V)
let () =
 let module B=Native in
 let universe=List.init 256 Fun.id in
 let exact formula expected=
   let count,nodes=B.count_exact_with_nodes universe formula in
   assert(count=Z.to_string expected);
   assert(nodes=B.count_nodes formula)
 in
 exact B.t (Z.shift_left Z.one 256);
 exact B.f Z.zero;
 exact (B.asserttrue 255) (Z.shift_left Z.one 255);
 exact B.(not' (asserttrue 255 &&& asserttrue 0)) (Z.mul (Z.of_int 3)(Z.shift_left Z.one 254));
 assert(B.count_exact [] B.t="1"); assert(B.count_exact [] B.f="0");
 (* Larger universes retain the generic exact contract, including absent bits. *)
 assert(B.count_exact (List.init 300 Fun.id) B.t=Z.to_string(Z.shift_left Z.one 300));
 let vars=[255;200;127;80;7;5;2;0] in
 let state=Random.State.make [|2026;7|] in
 let pool=ref [B.t;B.f] in
 for i=0 to 149 do
   let old=List.nth !pool (Random.State.int state(List.length !pool)) in
   let atom=B.asserttrue(List.nth vars(Random.State.int state(List.length vars))) in
   let value=match i mod 4 with 0->B.(old &&& atom)|1->B.(old ||| atom)|2->B.not' old|_->B.(old ||| not' atom) in
   pool:=value::!pool;
   let expected=ref 0 in B.iter(fun _->incr expected) vars value;
   let count,nodes=B.count_exact_with_nodes vars value in
   assert(count=string_of_int !expected);
   assert(nodes=B.count_nodes value);
   let complement,_=B.count_exact_with_nodes vars(B.not' value) in
   assert(Z.equal(Z.add(Z.of_string count)(Z.of_string complement))(Z.of_int 256));
   if i mod 25=0 then Robdds.C68MT.collect()
 done;
 (try ignore(B.count_exact [255] B.(asserttrue 255 ||| asserttrue 0));assert false with Invalid_argument _->());
 print_endline "Native exact 257-bit counts, fused physical nodes, sparse universes, complements and collection passed"

module Dag=struct
 type t=F|T|Node of int * int * t * t
 type key=int
 let views=ref 0
 let key=function F->0|T->1|Node(k,_,_,_)->k
 let view n=incr views;match n with F->`Terminal false|T->`Terminal true|Node(_,v,y,n)->`Node(v,y,n)
end
module Generic=Robdds.Count_exact.Make(V)(Dag)
let () =
 let shared=Dag.Node(2,0,Dag.T,Dag.F) in
 let graph=Dag.Node(3,199,shared,Dag.Node(4,80,shared,Dag.T)) in
 let count=Generic.count(List.init 200 Fun.id)graph in
 assert(count=Z.to_string(Z.mul(Z.of_int 5)(Z.shift_left Z.one 197)));
 assert(!(Dag.views)=5);
 print_endline "Generic exact counting visits each signed DAG node once across skipped levels"
