open Symbolic_layout

module Make (B : Robdds.Intf.S with type var = int) = struct
  open B
  open Symbolic_model.Make(B)
  let constant_bits width n=Array.init width(fun bit->if Z.testbit n bit then t else f)
  let compare_unsigned ~check left right =
    let at bits i=if i<Array.length bits then bits.(i) else f in
    let lower=ref t in
    for i=0 to max (Array.length left) (Array.length right)-1 do
      check();
      let a=at left i and b=at right i in
      lower:=(not' a &&& (b ||| !lower)) ||| (b &&& !lower)
    done;
    !lower

  let bits_le ?conjoin bits constant =
    let ( &&& )=Option.value ~default:(&&&) conjoin in
    let ( ||| )=Option.fold ~none:(|||) ~some:(fun conjoin a b->not'(conjoin (not' a) (not' b)))conjoin in
    if Z.sign constant<0 then f else if Z.numbits constant>Array.length bits then t else
    let less=ref f and same=ref t in
    for i=Array.length bits-1 downto 0 do
      if Z.testbit constant i then less:= !less ||| (!same &&& not' bits.(i));
      same:= !same &&& (if Z.testbit constant i then bits.(i) else not' bits.(i))
    done; !less ||| !same
  let add_bits ?conjoin width a b carry =
    let ( &&& )=Option.value ~default:(&&&) conjoin in
    let ( ||| )=Option.fold ~none:(|||) ~some:(fun conjoin a b->not'(conjoin (not' a) (not' b)))conjoin in
    let eq=Option.fold ~none:eq ~some:(fun _ a b->not' ((a &&& not' b) ||| (not' a &&& b)))conjoin in
    let carry=ref carry in
    Array.init width(fun i->let x=if i<Array.length a then a.(i) else f
      and y=if i<Array.length b then b.(i) else f in
      let result=eq (eq x y) !carry in
      carry:=(x &&& y) ||| (!carry &&& (x ||| y));result)
  let multiply_bits ?conjoin width bits coefficient =
    if Z.sign coefficient<0 then invalid_arg "multiply_bits: negative coefficient";
    let result=ref(Array.make width f) in
    for shift=0 to Z.numbits coefficient-1 do
      if Z.testbit coefficient shift then begin
        let shifted=Array.init width(fun bit->if bit>=shift && bit-shift<Array.length bits then bits.(bit-shift) else f) in
        result:=add_bits ?conjoin width !result shifted f
      end
    done;
    !result
  let divide_bits bits divisor =
    if Z.equal divisor Z.one then bits,t
    else if Z.popcount divisor=1 then begin
      let shift=min (Z.trailing_zeros divisor)(Array.length bits) in
      Array.sub bits shift (Array.length bits-shift),
      all(List.init shift(fun i->not' bits.(i)))
    end else begin
      (* The remainder is smaller than the divisor before each shift. *)
      let width=min (Array.length bits) (Z.numbits(Z.pred(Z.mul (Z.of_int 2) divisor))) in
      let remainder=ref(Array.make width f) in
      let quotient=Array.make(Array.length bits)f in
      let negative_divisor=constant_bits width (Z.neg divisor) in
      for i=Array.length bits-1 downto 0 do
        let shifted=Array.init width(fun j->if j=0 then bits.(i) else (!remainder).(j-1)) in
        let subtract=not'(bits_le shifted (Z.pred divisor)) in
        let difference=add_bits width shifted negative_divisor f in
        quotient.(i)<-subtract;
        remainder:=Array.map2(fun x y->(subtract &&& x) ||| (not' subtract &&& y))difference shifted
      done;
      quotient,bits_le !remainder Z.zero
    end
  let affine_numerator ?conjoin bounds tokens (constant,terms,_) =
    let lower,upper=List.fold_left(fun (low,high)(i,c)->
      let limit=Z.mul c bounds.(i) in
      if Z.sign c<0 then Z.add low limit,high else low,Z.add high limit
    )(constant,constant)terms in
    let signed=Z.sign lower<0 in
    let width=if signed then 1+max (Z.numbits(Z.pred(Z.abs lower)))(Z.numbits(Z.max Z.zero upper))
      else max 1(Z.numbits upper) in
    let bits=List.fold_left(fun bits (i,c)->
      let product=multiply_bits ?conjoin width (Deferred.force tokens.(i))(Z.abs c) in
      if Z.sign c<0 then add_bits ?conjoin width bits (Array.map not' product)t
      else add_bits ?conjoin width bits product f
    )(constant_bits width constant)terms in
    bits,(if signed then not' bits.(width-1) else t)

  let signed_le ?conjoin bits nonnegative limit =
    let ( &&& )=Option.value ~default:(&&&) conjoin in
    let ( ||| )=Option.fold ~none:(|||) ~some:(fun conjoin a b->not'(conjoin (not' a) (not' b)))conjoin in
    if Z.sign limit>=0 then not' nonnegative ||| bits_le ?conjoin bits limit
    else not' nonnegative &&& bits_le ?conjoin bits (Z.add limit (Z.shift_left Z.one (Array.length bits)))

  (* Compile a weighted inequality by branching on its predicates in variable
     order. Its remaining weight bounds prune thresholds and the suffix gcd
     merges thresholds that describe the same comparison. *)
  let weighted_le ?report ?conjoin ~check terms limit =
    let ( &&& )=Option.value ~default:(&&&) conjoin in
    let ( ||| )=Option.fold ~none:(|||) ~some:(fun conjoin a b->
      not'(conjoin (not' a) (not' b)))conjoin in
    let n=Array.length terms in
    let maximum=Array.make (n+1) Z.zero and divisor=Array.make (n+1) Z.zero in
    for i=n-1 downto 0 do
      let _,weight=terms.(i) in
      maximum.(i)<-Z.add weight maximum.(i+1);
      divisor.(i)<-Z.gcd weight divisor.(i+1)
    done;
    let memo=Array.init n(fun _->Hashtbl.create 8) in
    let remaining=ref 100_000 in
    let exception Too_many_thresholds in
    let rec visit i limit =
      if Z.sign limit<0 then f
      else if Z.geq limit maximum.(i) then t
      else begin
        let limit=if Z.equal divisor.(i) Z.one then limit else Z.sub limit (Z.erem limit divisor.(i)) in
        match Hashtbl.find_opt memo.(i) limit with
        | Some result->result
        | None->
          check();
          if !remaining=0 then raise Too_many_thresholds;
          decr remaining;
          if !remaining land 1023=0 then Option.iter(fun f->f (100_000- !remaining))report;
          let predicate,weight=terms.(i) in
          let without=visit (i+1) limit in
          let with_bit=visit (i+1) (Z.sub limit weight) in
          (* All weights are positive, so with_bit implies without. *)
          let result=without &&& (not' predicate ||| with_bit) in
          Hashtbl.add memo.(i) limit result;
          result
      end in
    try Some(visit 0 limit) with Too_many_thresholds->None

  let token_sum_domain ~check ~conjoin model total =
    let places=Array.length model.net.places in
    let encoded_sum=match model.reduction with
      | None->false
      | Some reduction->
        let open Petri_reduction.Equations in
        let covers size coefficient terms =
          List.length terms=size &&
          List.for_all(fun (_,weight)->Z.equal weight coefficient)terms in
        (* The layout can already enforce the sum by reconstructing one
           place, or by keeping the equation as a residual constraint. *)
        List.exists(fun (_,eq)->
          check();
          let constant,terms,unit=numerator eq in
          Z.equal constant (Z.mul total unit) && covers (places-1) (Z.neg unit) terms
        )(Reduction.equations reduction) ||
        List.exists(fun eq->
          check();
          let constant,terms,unit=numerator eq in
          (Z.equal constant (Z.mul total unit) && covers places (Z.neg unit) terms) ||
          (Z.equal constant (Z.neg(Z.mul total unit)) && covers places unit terms)
        )(Reduction.residual reduction) in
    let valid=domain model in
    if encoded_sum then Some valid else
    let terms=Array.to_list(Array.mapi(fun place support->
      check();
      let rank=List.fold_left max 0 support in
      token_bits model place |> Array.to_list |> List.mapi(fun bit predicate->
        rank,(predicate,Z.shift_left Z.one bit))
    )model.place_support) |> List.concat
      |> List.stable_sort(fun (a,_) (b,_)->V.compare a b)
      |> List.map snd |> Array.of_list in
    Option.bind (weighted_le ~check ~conjoin terms total) (fun at_most->
      Option.map(fun below->conjoin valid (conjoin at_most (not' below)))
        (weighted_le ~check ~conjoin terms (Z.pred total)))

end
