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

module Column = Map.Make(Int)
module Rows = Set.Make(Int)

let eliminate ~check ~initial ~constants ~columns vectors =
  let n=Array.length initial in
  let rows=Array.map(fun vector->
    let row,total=List.fold_left(fun (row,total) (i,value)->
      if Option.is_some constants.(i) then row,total
      else Column.add i (Q.of_bigint value) row,Z.add total (Z.mul value initial.(i)))
      (Column.empty,Z.zero)vector in
    if Z.sign total=0 then row else Column.add n (Q.of_bigint total) row)vectors in
  let users=Array.make n Rows.empty in
  let entries=ref 0 in
  Array.iteri(fun r row->
    entries:= !entries+Column.cardinal row;
    Column.iter(fun i _->if i<n then users.(i)<-Rows.add r users.(i))row)rows;
  let limit=max 1_000_000 !entries in
  let exception Fill_limit in
  let set r row =
    let old=rows.(r) in
    entries:= !entries+Column.cardinal row-Column.cardinal old;
    if !entries>limit then raise Fill_limit;
    Column.iter(fun i _->if i<n && not(Column.mem i row) then users.(i)<-Rows.remove r users.(i))old;
    Column.iter(fun i _->if i<n && not(Column.mem i old) then users.(i)<-Rows.add r users.(i))row;
    rows.(r)<-row in
  let indices=Array.init(Array.length rows)Fun.id and positions=Array.init(Array.length rows)Fun.id in
  let rank=ref 0 and pivots=ref [] in
  let coeff i row=Option.value ~default:Q.zero (Column.find_opt i row) in
  let expression pivot row =
    {constant=coeff n row;terms=Column.bindings row
      |> List.filter_map(fun (i,q)->if i=n || Some i=pivot then None else Some(i,Q.neg q))} in
  try
    List.iter(fun col->
      check();
      let best=Rows.fold(fun r candidate->
        if positions.(r)< !rank then candidate else
        let score=Column.cardinal rows.(r),positions.(r),r in
        if Option.fold ~none:true ~some:(fun other->score<other)candidate then Some score else candidate
      )users.(col)None in
      match best with
      | None->()
      | Some(_,position,r)->
        let displaced=indices.(!rank) in
        indices.(!rank)<-r;indices.(position)<-displaced;
        positions.(r)<- !rank;positions.(displaced)<-position;
        let divisor=Column.find col rows.(r) in
        let pivot=Column.map(fun q->Q.div q divisor)rows.(r) in
        set r pivot;
        Rows.iter(fun j->if j<>r then begin
          let factor=Column.find col rows.(j) in
          let updated=Column.merge(fun _ a b->match a,b with
            | value,None->value
            | _,Some q->
              let value=Q.sub (Option.value ~default:Q.zero a) (Q.mul factor q) in
              if Q.sign value=0 then None else Some value)rows.(j)pivot in
          set j updated
        end)users.(col);
        pivots:=(col,r)::!pivots;
        incr rank)columns;
    let equations=List.rev_map(fun (i,r)->i,expression (Some i) rows.(r))!pivots in
    let residual=List.init(Array.length rows- !rank)(fun i->expression None rows.(indices.(!rank+i)))
      |> List.filter(fun eq->eq.terms<>[] || Q.sign eq.constant<>0)
      |> List.sort_uniq compare in
    equations,residual,false
  with Fill_limit->[],[],true

let verify ~initial ~effects pivot equation =
  let target=Option.fold ~none:Q.zero ~some:(fun i->Q.of_bigint initial.(i))pivot in
  if not(Q.equal (evaluate equation initial) target) then false else
  let changes=Hashtbl.create 16 in
  let add coefficient i=
    List.iter(fun (t,d)->
      let current=Option.value ~default:Q.zero (Hashtbl.find_opt changes t) in
      let next=Q.add current (Q.mul coefficient (Q.of_bigint d)) in
      if Q.sign next=0 then Hashtbl.remove changes t else Hashtbl.replace changes t next
    )effects.(i) in
  List.iter(fun (i,q)->add q i)equation.terms;
  Option.iter(add Q.minus_one)pivot;
  Hashtbl.length changes=0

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
