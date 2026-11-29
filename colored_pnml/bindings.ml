open Model

let rec is_bound env expression =
  match expression.value with
  | Variable v->env.(v)>=0
  | Shift(x,_)->is_bound env x
  | Tuple fields->Array.for_all(is_bound env)fields
  | Alternatives terms->List.for_all(is_bound env)terms
  | Constant _ | All | Subset _->true

(* An unbound comparison may still become true. For a conjunction it is
   enough to refute one operand. For a disjunction all operands must fail. *)
let rec possible ~check env = function
  | True->true
  | And terms->List.for_all(possible ~check env)terms
  | Or terms->List.exists(possible ~check env)terms
  | Compare(_,a,b) as guard->
    not(is_bound env a && is_bound env b) || check_guard ~check env guard

let complete ~check model event env emit =
  let rec visit = function
    | []->if check_guard ~check env event.guard then emit env
    | v::rest when env.(v)>=0->visit rest
    | v::rest->
      for color=0 to model.variables.(v).size-1 do
        check();
        env.(v)<-color;
        if possible ~check env event.guard then visit rest
      done;
      env.(v)<- -1 in
  if possible ~check env event.guard then visit event.variables

let bags ~check env arcs =
  List.fold_left(fun bags arc->
      check();
      let bag=evaluate ~check env arc.inscription in
      if Int_map.is_empty bag then bags else
      Int_map.update arc.place (fun old->Some(match old with None->bag | Some other->merge other bag))bags)
    Int_map.empty arcs
