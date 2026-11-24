type affine = { constant : Q.t; terms : (int * Q.t) list }

let reconstruct (group : Agglomeration.group) pivot =
  let index = Array.find_index ((=) pivot) group.Agglomeration.places |> Option.get in
  let pivot_coefficient = Q.of_bigint group.coefficients.(index) in
  let terms = Array.to_list (Array.mapi (fun i place -> i, place) group.places)
    |> List.filter_map (fun (i, place) -> if i = index then None
      else Some (place, Q.neg (Q.div (Q.of_bigint group.coefficients.(i)) pivot_coefficient))) in
  { constant = Q.div (Q.of_bigint group.total) pivot_coefficient; terms }

let evaluate equation marking =
  let value = List.fold_left (fun acc (place, coefficient) ->
    let token = Q.of_bigint marking.(place) in
    Q.add acc (Q.mul coefficient token)) Q.zero equation.terms in
  Q.add equation.constant value

let evaluate_integer equation marking =
  let value = evaluate equation marking in
  if not (Z.equal (Q.den value) Z.one) then invalid_arg "reconstruction equation is not integral";
  Q.num value
