module Int_set = Set.Make(Int)

type relation =
  | Event of string
  | Union of relation list
  | Product of relation list
  | Identity

type states =
  | Initial
  | Apply of relation * states
  | Union_states of states list
  | Intersect of states * states
  | Exists of int list * states
  | Rename of (int * int) list * states

type factor = { label:string; support:int list }
type schedule = {
  order : int array;
  quantify_after : Int_set.t array;
  final_quantify : Int_set.t;
  estimated_peak_support : int;
}

let set xs=List.fold_left(fun result item->Int_set.add item result)Int_set.empty xs
let union a b=Int_set.union a b

(* Greedy minimum-live-support join order. Quantified source variables leave
   the active support immediately after their final factor. *)
let order_factors ~quantify factors =
  let quantify=set quantify in
  let count=Array.length factors in
  let supports=Array.map(fun factor->set factor.support)factors in
  let remaining=Array.make count true and order=Array.make count 0 in
  let after=Array.make count Int_set.empty in
  let active=ref Int_set.empty and peak=ref 0 in
  for step=0 to count-1 do
    let best=ref (-1) and best_score=ref max_int in
    for i=0 to count-1 do
      if remaining.(i) then begin
        let score=Int_set.cardinal(union !active supports.(i)) in
        if score < !best_score || (score = !best_score && ( !best < 0 || i < !best)) then begin
          best:=i;best_score:=score
        end
      end
    done;
    let chosen= !best in
    remaining.(chosen)<-false;
    order.(step)<-chosen;
    let next=union !active supports.(chosen) in
    peak:=max !peak (Int_set.cardinal next);
    let last_uses=Int_set.filter(fun variable->
      Int_set.mem variable quantify &&
      not(Array.exists(fun i->remaining.(i) && Int_set.mem variable supports.(i))
        (Array.init count Fun.id)))next in
    after.(step)<-last_uses;
    active:=Int_set.diff next last_uses
  done;
  let quantified=Array.fold_left Int_set.union Int_set.empty after in
  {order;quantify_after=after;final_quantify=Int_set.diff quantify quantified;
   estimated_peak_support= !peak}

let support_stats schedule factors =
  `Assoc["factor_count",`Int(Array.length factors);
    "factor_order",`List(Array.to_list schedule.order |> List.map(fun i->`String factors.(i).label));
    "early_quantified_variables",`Int(Array.fold_left(fun n set->n+Int_set.cardinal set)0 schedule.quantify_after);
    "final_quantified_variables",`Int(Int_set.cardinal schedule.final_quantify);
    "estimated_peak_support",`Int schedule.estimated_peak_support]

let rec relation_to_json = function
  | Event id -> `Assoc["event",`String id]
  | Identity -> `String "identity"
  | Union items -> `Assoc["union",`List(List.map relation_to_json items)]
  | Product items -> `Assoc["product",`List(List.map relation_to_json items)]

let rec states_to_json = function
  | Initial -> `String "initial"
  | Apply(relation,state) -> `Assoc["apply",relation_to_json relation;"to",states_to_json state]
  | Union_states states -> `Assoc["union",`List(List.map states_to_json states)]
  | Intersect(left,right) -> `Assoc["intersect",`List[states_to_json left;states_to_json right]]
  | Exists(variables,state) -> `Assoc["exists",`Assoc["variables",`List(List.map(fun i->`Int i)variables);
      "states",states_to_json state]]
  | Rename(mapping,state) -> `Assoc["rename",`Assoc["mapping",`List(List.map(fun(a,b)->`List[`Int a;`Int b])mapping);
      "states",states_to_json state]]
