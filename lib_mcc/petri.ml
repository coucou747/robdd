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
