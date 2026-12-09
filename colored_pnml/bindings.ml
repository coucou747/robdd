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

type variable = {
  index:int;
  sort:sort;
  lower:int;
  upper:int;
  pending:(comparison * expression) list;
}

type search = { guard:guard; ordered:variable list }

let reverse = function Eq->Eq | Ne->Ne | Lt->Gt | Le->Ge | Gt->Lt | Ge->Le

let restrict ~check env sort (lower,upper) (op,rhs) =
  let rank=scalar ~check env rhs in
  let rank=match sort.domain,rhs.sort.domain with
    | Range(start,_),Range(other,_) when not(Z.equal start other)->
      let adjusted=Z.add (Z.of_int rank) (Z.sub other start) in
      Z.to_int (Z.max Z.minus_one (Z.min (Z.of_int sort.size) adjusted))
    | _->rank in
  let before=max 0 (min sort.size rank) in
  let after=if rank>=sort.size then sort.size else rank+1 in
  match op with
  | Eq->max lower before,min upper after
  | Lt->lower,min upper before
  | Le->lower,min upper after
  | Gt->max lower after,upper
  | Ge->max lower before,upper
  | Ne->lower,upper

let prepare ~check model (event:event) =
  let constraints=Hashtbl.create (List.length event.variables) in
  let add index op rhs =
    let previous=Option.value ~default:[] (Hashtbl.find_opt constraints index) in
    Hashtbl.replace constraints index ((op,rhs)::previous) in
  (* Every conjunct must hold. A restriction inside a disjunction may be optional. *)
  let rec collect = function
    | And terms->List.iter collect terms
    | Compare((Eq | Lt | Le | Gt | Ge) as op,l,r)->
      (match l.value with Variable index->add index op r | _->());
      (match r.value with Variable index->add index (reverse op) l | _->())
    | _->() in
  collect event.guard;
  let env=if Hashtbl.length constraints=0 then [||] else Array.make (Array.length model.variables) (-1) in
  let ordered=List.map(fun index->
      let sort=model.variables.(index) in
      let initial,pending=Option.value ~default:[] (Hashtbl.find_opt constraints index)
        |> List.partition(fun (_,rhs)->is_bound env rhs) in
      let lower,upper=List.fold_left (restrict ~check env sort) (0,sort.size) initial in
      {index;sort;lower;upper;pending})event.variables in
  let width v=max 0 (v.upper-v.lower) in
  let ordered=List.stable_sort(fun a b->Int.compare (width a) (width b))ordered in
  {guard=event.guard;ordered}

let complete ?range ?(partial=false) ~check search env emit =
  let rec visit = function
    | []->if (if partial then possible ~check env search.guard else check_guard ~check env search.guard) then emit env
    | v::rest when env.(v.index)>=0->visit rest
    | v::rest when possible ~check env search.guard->
      let lower,upper=List.fold_left(fun bounds ((_,rhs) as constraint_)->
          if is_bound env rhs then restrict ~check env v.sort bounds constraint_ else bounds)
          (v.lower,v.upper) v.pending in
      for color=lower to upper-1 do
        check();
        env.(v.index)<-color;
        visit rest
      done;
      env.(v.index)<- -1
    | _->() in
  let ordered=match range,search.ordered with
    | Some(first,last),v::rest->{v with lower=max first v.lower;upper=min last v.upper}::rest
    | _->search.ordered in
  visit ordered

let bags ~check env arcs =
  List.fold_left(fun bags arc->
      check();
      let bag=evaluate ~check env arc.inscription in
      if Int_map.is_empty bag then bags else
      Int_map.update arc.place (fun old->Some(match old with None->bag | Some other->merge other bag))bags)
    Int_map.empty arcs
