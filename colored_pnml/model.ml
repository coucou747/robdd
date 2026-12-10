module Int_map = Map.Make(Int)
module Int_set = Set.Make(Int)

exception Unsupported of string
let unsupported message = raise (Unsupported message)

type sort = { name:string; size:int; domain:domain }
and domain = Dot | Enumeration of bool | Range of Z.t * Z.t | Product of sort array

type expression = { sort:sort; value:value }
and value =
  | Constant of int
  | Variable of int
  | Shift of expression * int
  | Tuple of expression array
  | All
  | Subset of int list
  | Alternatives of expression list

type multiset =
  | Number of Z.t * expression
  | Add of multiset list
  | Subtract of multiset * multiset list

type comparison = Eq | Ne | Lt | Le | Gt | Ge
type guard =
  | True
  | Compare of comparison * expression * expression
  | And of guard list
  | Or of guard list

type tokens = Z.t Int_map.t
type place = { id:string; sort:sort; initial:tokens }
type arc = { place:int; inscription:multiset }
type event = { id:string; inputs:arc list; outputs:arc list; guard:guard; variables:int list }
type t = { places:place array; events:event array; variables:sort array }

let product sizes =
  Array.fold_left (fun n size->
      if n>max_int/size then unsupported "color domain exceeds the range of an OCaml integer";
      n*size) 1 sizes

let decode sorts rank =
  let rank=ref rank in
  let values=Array.make (Array.length sorts) 0 in
  for i=Array.length sorts-1 downto 0 do
    values.(i)<- !rank mod sorts.(i).size;
    rank:= !rank/sorts.(i).size
  done;
  values

let shift sort rank delta =
  let rank=rank+delta in
  if rank<0 then sort.size-1 else if rank>=sort.size then 0 else rank

let rec singleton expression =
  match expression.value with
  | Constant _ | Variable _->true
  | Shift(arg,_)->singleton arg
  | Tuple fields->Array.for_all singleton fields
  | All | Subset _ | Alternatives _->false

let rec each_value ~check env expression emit =
  match expression.value with
  | Constant n->emit n
  | Variable v->
    if v>=Array.length env || env.(v)<0 then unsupported "unbound color variable";
    emit env.(v)
  | Shift(arg,delta)->each_value ~check env arg (fun n->emit(shift expression.sort n delta))
  | All->for rank=0 to expression.sort.size-1 do check();emit rank done
  | Subset ranks->List.iter(fun rank->check();emit rank)ranks
  | Alternatives terms->List.iter(fun term->each_value ~check env term emit)terms
  | Tuple fields->
    let rec visit i rank =
      if i=Array.length fields then emit rank else
      each_value ~check env fields.(i) (fun n->visit (i+1) (rank*fields.(i).sort.size+n)) in
    visit 0 0

let add_token rank amount bag =
  Int_map.update rank (fun old->
      let total=Z.add amount (Option.value ~default:Z.zero old) in
      if Z.sign total>0 then Some total else None)bag

let merge a b = Int_map.fold add_token b a

let rec evaluate ~check env = function
  | Number(weight,value)->
    if Z.equal weight Z.zero then Int_map.empty else
    let result=ref Int_map.empty in
    each_value ~check env value (fun rank->result:=add_token rank weight !result);
    !result
  | Add terms->List.fold_left(fun acc term->merge acc (evaluate ~check env term))Int_map.empty terms
  | Subtract(first,rest)->
    List.fold_left(fun bag term->Int_map.fold(fun rank n->add_token rank (Z.neg n))
        (evaluate ~check env term) bag)(evaluate ~check env first)rest

let scalar ~check env expression =
  let value=ref None in
  each_value ~check env expression (fun rank->
      if Option.is_some !value then unsupported "guard operand is a set";
      value:=Some rank);
  match !value with Some rank->rank | None->unsupported "missing guard operand"

let comparison ~check env l r =
  let get expression =
    let rank=scalar ~check env expression in
    match expression.sort.domain with Range(start,_)->Z.add start (Z.of_int rank) | _->Z.of_int rank in
  Z.compare (get l) (get r)

let rec check_guard ~check env = function
  | True->true
  | And terms->List.for_all(check_guard ~check env)terms
  | Or terms->List.exists(check_guard ~check env)terms
  | Compare(op,left,right)->
    let order=comparison ~check env left right in
    match op with Eq->order=0 | Ne->order<>0 | Lt->order<0 | Le->order<=0 | Gt->order>0 | Ge->order>=0

let rec cardinality expression =
  match expression.value with
  | All->Z.of_int expression.sort.size
  | Subset ranks->Z.of_int(List.length ranks)
  | Alternatives terms->List.fold_left(fun n term->Z.add n (cardinality term))Z.zero terms
  | Tuple fields->Array.fold_left(fun n field->Z.mul n (cardinality field))Z.one fields
  | Shift(arg,_)->cardinality arg
  | Constant _ | Variable _->Z.one

let rec fixed_count = function
  | Number(weight,expr)->Some(Z.mul weight (cardinality expr))
  | Add terms->
    List.fold_left(fun acc term->Option.bind acc(fun n->Option.map(Z.add n)(fixed_count term)))
      (Some Z.zero)terms
  | Subtract _->None

let conserves_place model place =
  let total arcs =
    List.fold_left(fun acc arc->
        if arc.place<>place then acc else
          Option.bind acc(fun n->Option.map(Z.add n)(fixed_count arc.inscription)))(Some Z.zero)arcs in
  Array.for_all(fun event->
      match total event.inputs,total event.outputs with
      | Some a,Some b->Z.equal a b
      | _->false)model.events

let preserves_marking place event =
  let rec terms acc = function
    | Add parts -> List.fold_left terms acc parts
    | term -> term::acc in
  let inscriptions arcs =
    List.fold_left (fun acc arc->
        if arc.place=place then terms acc arc.inscription else acc) [] arcs
    |> List.sort compare in
  inscriptions event.inputs=inscriptions event.outputs

let constant_marking model place =
  Array.for_all(preserves_marking place)model.events
