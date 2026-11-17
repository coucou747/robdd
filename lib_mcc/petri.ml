type place = { id:string; initial:Z.t }
type transition = { id:string; pre:Z.t array; post:Z.t array }
type t = { places:place array; transitions:transition array; metadata:Xml.t list }
let initial net = Array.map (fun (p:place)->p.initial) net.places
let enabled tr marking = Array.for_all2 (fun value needed->Z.geq value needed) marking tr.pre
let fire tr marking =
  if not (enabled tr marking) then invalid_arg "Petri.fire: disabled transition";
  Array.mapi (fun i value->Z.add (Z.sub value tr.pre.(i)) tr.post.(i)) marking
let successors net marking = Array.to_list net.transitions |> List.filter_map (fun tr->
  if enabled tr marking then Some(tr.id,fire tr marking) else None)
let place_index net id =
  let found=ref None in Array.iteri (fun i (p:place)->if p.id=id then found:=Some i) net.places;
  match !found with Some i->i | None->Status.fail Invalid_input ("unknown place "^id)
let transition net id = match Array.find_opt (fun (tr:transition)->tr.id=id) net.transitions with
 | Some tr->tr | None->Status.fail Invalid_input ("unknown transition "^id)
