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

let eliminate ~check ~initial ~constants ~columns vectors =
  let n = Array.length initial in
  let rows = Array.map (fun vector ->
    let total = ref Z.zero in
    let row = Array.init (n + 1) (fun i ->
      if i = n then Q.of_bigint !total else
      match constants.(i) with
      | Some _ -> Q.zero
      | None ->
        total := Z.add !total (Z.mul vector.(i) initial.(i));
        Q.of_bigint vector.(i)) in
    row) vectors in
  let rank = ref 0 and pivots = ref [] in
  let support row = Array.fold_left (fun n c -> if Q.sign c = 0 then n else n+1) 0 row in
  List.iter (fun col ->
    check ();
    let pivot = ref None and size = ref max_int in
    for r = !rank to Array.length rows - 1 do
      if Q.sign rows.(r).(col) <> 0 then begin
        let count = support rows.(r) in
        if count < !size then (pivot := Some r; size := count)
      end
    done;
    match !pivot with
    | None -> ()
    | Some r ->
      let row = rows.(r) in
      rows.(r) <- rows.(!rank);
      rows.(!rank) <- row;
      let divisor = row.(col) in
      for i = 0 to n do row.(i) <- Q.div row.(i) divisor done;
      Array.iteri (fun j other ->
        if j <> !rank && Q.sign other.(col) <> 0 then begin
          let factor = other.(col) in
          for i = 0 to n do
            if Q.sign row.(i) <> 0 then other.(i) <- Q.sub other.(i) (Q.mul factor row.(i))
          done
        end) rows;
      pivots := col :: !pivots;
      incr rank
  ) columns;
  let expression pivot row =
    let terms = ref [] in
    for i = n - 1 downto 0 do
      if Some i <> pivot && Q.sign row.(i) <> 0 then terms := (i, Q.neg row.(i)) :: !terms
    done;
    {constant=row.(n); terms= !terms} in
  let equations = List.rev !pivots |> List.mapi (fun r i -> i, expression (Some i) rows.(r)) in
  let residual = List.init (Array.length rows - !rank) (fun r -> expression None rows.(r + !rank))
    |> List.filter (fun eq -> eq.terms <> [] || Q.sign eq.constant <> 0)
    |> List.sort_uniq compare in
  equations, residual

let verify ~initial ~deltas pivot equation =
  let linear marking = List.fold_left (fun value (i, coefficient) ->
    Q.add value (Q.mul coefficient (Q.of_bigint marking.(i)))) Q.zero equation.terms in
  let target values = match pivot with None -> Q.zero | Some i -> Q.of_bigint values.(i) in
  Q.equal (evaluate equation initial) (target initial)
  && List.for_all (fun delta -> Q.equal (linear delta) (target delta)) deltas

(* Exchange a reconstructed place with one of its stored inputs, preserving
   all equations in the new set of coordinates. *)
let exchange ~keep ~remove equations residual =
  let old=List.assoc keep equations in
  let coeff=List.assoc remove old.terms in
  let terms=List.filter_map(fun (i,c)->
    if i=remove then None else Some(i,Q.neg(Q.div c coeff)))old.terms in
  let replacement={constant=Q.neg(Q.div old.constant coeff);
                   terms=List.sort compare ((keep,Q.inv coeff)::terms)} in
  let substitute equation =
    match List.assoc_opt remove equation.terms with
    | None->equation
    | Some factor->
      let base=List.filter(fun (i,_)->i<>remove)equation.terms in
      let terms=List.merge (fun (i,_) (j,_)->Int.compare i j)base
        (List.map(fun (i,c)->i,Q.mul factor c)replacement.terms) in
      let rec combine=function
        | (i,c)::(j,d)::rest when i=j->combine((i,Q.add c d)::rest)
        | (i,c)::rest when Q.sign c<>0->(i,c)::combine rest
        | _::rest->combine rest
        | []->[] in
      {constant=Q.add equation.constant (Q.mul factor replacement.constant);terms=combine terms} in
  List.map(fun (i,e)->if i=keep then remove,replacement else i,substitute e)equations,
  List.map substitute residual

let numerator equation =
  let denominator = List.fold_left (fun d (_, c) -> Z.lcm d (Q.den c))
    (Q.den equation.constant) equation.terms in
  let scale q = Z.mul (Q.num q) (Z.divexact denominator (Q.den q)) in
  scale equation.constant, List.map (fun (i, c) -> i, scale c) equation.terms, denominator
