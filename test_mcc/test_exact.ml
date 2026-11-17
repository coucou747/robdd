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
