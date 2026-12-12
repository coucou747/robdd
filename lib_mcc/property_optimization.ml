(* Backends accept only certified reductions. A pass can make progress by
   changing the model or by publishing another verdict. *)
let run ~check ~available ~pending ~prove ~reduce ~symmetry ~split model =
  let rec loop pass model =
    check();
    let before=List.length(pending ()) in
    if before=0 || not(available ()) then model else begin
      prove ~pass model;
      if pending ()=[] then model else
      let reduced=reduce model in
      let model=Option.value ~default:model reduced in
      if available () then begin
        let quotient=symmetry model in
        split model quotient
      end;
      if (Option.is_some reduced || List.length(pending ())<before) && available ()
      then loop (pass+1) model else model
    end in
  loop 1 model

(* A proof of absence of a disjunction is also a proof of absence of each
   alternative. Keep all other predicates intact. *)
let rec absent_parts emit = function
  | Property.Or xs->List.iter (absent_parts emit) xs
  | Property.Neg(Property.And xs)->
    List.iter(fun x->absent_parts emit (Property.Neg x))xs
  | Property.Neg(Property.Neg x)->absent_parts emit x
  | f->emit f

let known ~absent formula =
  if absent formula then Some false
  else if absent (Property.Neg formula) then Some true
  else None

let rewrite ?(absent=fun _->false) ~check ~dead ~constant formula =
  let rec integer = function
    | Property.Tokens ids as value->
      let total,places=List.fold_left(fun (total,places) id->
        match constant id with
        | None->total,id::places
        | Some n->Z.add total n,places)(Z.zero,[])ids in
      if List.length places=List.length ids then value else
      (match List.rev places with
       | []->Property.Constant total
       | places when Z.equal total Z.zero->Property.Tokens places
       | places->Property.Sum[Property.Constant total;Property.Tokens places])
    | Property.Sum xs->Property.Sum(List.map integer xs)
    | Property.Product xs->Property.Product(List.map integer xs)
    | Property.Difference(a,b)->Property.Difference(integer a,integer b)
    | value->value in
  Property.simplify_ctl ~check ~known:(known ~absent) (function
    | Property.Fireable ids->
      (match List.filter(fun id->not(dead id))ids with []->Property.False | ids->Property.Fireable ids)
    | Property.Le(a,b)->
      (match integer a,integer b with
       | Property.Constant a,Property.Constant b->if Z.leq a b then Property.True else Property.False
       | a,b->Property.Le(a,b))
    | value->value) formula
