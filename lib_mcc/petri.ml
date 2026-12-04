type place = { id:string; initial:Z.t }
module Arcs = Petri_reduction.Net
type transition = Arcs.transition = { id:string; pre:Arcs.arcs; post:Arcs.arcs; delta:Arcs.arcs }
type t = { places:place array; transitions:transition array; metadata:Xml.t list }
let initial net = Array.map (fun (p:place)->p.initial) net.places
let pre tr i=Arcs.weight i tr.pre
let delta tr i=Arcs.weight i tr.delta
let touches tr i=Z.sign(pre tr i)<>0 || Z.sign(Arcs.weight i tr.post)<>0
let transition_of_arrays id pre post=Arcs.of_dense id pre post
let enabled tr marking = List.for_all(fun (i,n)->Z.geq marking.(i) n)tr.pre

let unit_marked_graph ~check net =
  let places=Array.length net.places in
  let producer=Array.make places (-1) and consumer=Array.make places (-1) in
  let exception Mismatch in
  let record transition endpoints (place,weight) =
    if endpoints.(place)>=0 || not(Z.equal weight Z.one) then raise Mismatch;
    endpoints.(place)<-transition in
  try
    Array.iteri(fun i tr->
      check();
      List.iter (record i consumer) tr.pre;
      List.iter (record i producer) tr.post
    )net.transitions;
    if Array.exists ((=) (-1)) producer || Array.exists ((=) (-1)) consumer then None
    else Some(producer,consumer)
  with Mismatch->None

let is_unit_marked_graph ~check net =
  Option.is_some(unit_marked_graph ~check net)

(* Before the kth firing, p holds marking[p] + (k-1) * delta[p].
   The caller has already checked that the first firing is enabled. *)
let max_enabled_repetitions tr marking =
  let rec repetitions limit inputs effects = match inputs,effects with
    | (p,need)::rest,(q,change)::tail when p=q->
      let limit=if Z.sign change>=0 then limit else
        let count=Z.succ(Z.div (Z.sub marking.(p) need) (Z.neg change)) in
        Some(match limit with None->count | Some previous->Z.min previous count) in
      repetitions limit rest tail
    | (p,_)::rest,(q,_)::_ when p<q->repetitions limit rest effects
    | _::_,_::tail->repetitions limit inputs tail
    | _->limit in
  repetitions None tr.pre tr.delta

let seed_repeated_firing_bounds ~check ~eligible net initial bounds =
  Array.iter(fun tr->
    check();
    if List.exists(fun (p,change)->Z.sign change>0 && eligible p)tr.delta
       && enabled tr initial then
      match max_enabled_repetitions tr initial with
      | Some count when Z.gt count Z.one->
        List.iter(fun (p,change)->
          if Z.sign change>0 && eligible p then
            bounds.(p)<-Z.max bounds.(p) (Z.add initial.(p) (Z.mul count change))
        )tr.delta
      | _->()
  )net.transitions

let fire tr marking =
  if not (enabled tr marking) then invalid_arg "Petri.fire: disabled transition";
  let next=Array.copy marking in
  List.iter(fun (i,d)->next.(i)<-Z.add next.(i) d)tr.delta;
  next
let successors net marking = Array.to_list net.transitions |> List.filter_map (fun tr->
  if enabled tr marking then Some(tr.id,fire tr marking) else None)
let place_index net id =
  let found=ref None in Array.iteri (fun i (p:place)->if p.id=id then found:=Some i) net.places;
  match !found with Some i->i | None->Status.fail Invalid_input ("unknown place "^id)
let transition net id = match Array.find_opt (fun (tr:transition)->tr.id=id) net.transitions with
 | Some tr->tr | None->Status.fail Invalid_input ("unknown transition "^id)
