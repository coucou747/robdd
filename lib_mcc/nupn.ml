let words text=String.split_on_char ' ' (String.map(fun c->if c='\n' || c='\t' || c='\r' then ' ' else c) text) |> List.filter((<>)"")
let order_force ?(check=(fun()->())) net groups =
 let groups=Array.of_list groups in
 let count=Array.length groups in
 let unit_of=Array.make (Array.length net.Petri.places) 0 in
 Array.iteri(fun unit places->Array.iter(fun place->unit_of.(place)<-unit)places)groups;
 let edges=Array.to_list net.transitions |> List.filter_map(fun (tr:Petri.transition)->
   check();
   let touched=ref [] in
   List.iter(fun place->touched:=unit_of.(place)::!touched)(Petri.Arcs.touched tr);
   match List.sort_uniq Int.compare !touched with
   | [] | [_]->None
   | units->Some(Array.of_list units)) in
 let ranks order=
   let rank=Array.make count 0 in
   Array.iteri(fun position unit->rank.(unit)<-position)order;
   rank in
 let span rank=List.fold_left(fun total units->
   let first=rank.(units.(0)) in
   let low,high=Array.fold_left(fun (low,high) unit->
     min low rank.(unit),max high rank.(unit))(first,first)units in
   total+high-low)0 edges in
 (* Move each unit toward the average center of the transitions touching it.
    Keep the current order when the total span stops improving. *)
 let rec refine remaining order rank cost =
   if remaining=0 then order else begin
     check();
     let totals=Array.make count 0. and degree=Array.make count 0 in
     List.iter(fun units->
       let sum=Array.fold_left(fun sum unit->sum+.float rank.(unit))0. units in
       let center=sum/.float(Array.length units) in
       Array.iter(fun unit->totals.(unit)<-totals.(unit)+.center;degree.(unit)<-degree.(unit)+1)units)edges;
     let targets=Array.mapi(fun unit total->
       if degree.(unit)=0 then float rank.(unit) else total/.float degree.(unit))totals in
     let next=Array.copy order in
     Array.stable_sort(fun a b->Float.compare targets.(a) targets.(b))next;
     let next_rank=ranks next in
     let next_cost=span next_rank in
     if next_cost<cost then refine (remaining-1) next next_rank next_cost else order
   end in
 let initial=Array.init count Fun.id in
 let rank=ranks initial in
 let order=refine 20 initial rank (span rank) in
 Array.to_list(Array.map(fun unit->groups.(unit))order)

let certify ~check net groups =
 let groups=Array.of_list groups in
 let count=Array.length groups in
 let sum places tokens=Array.fold_left(fun acc i->Z.add acc tokens.(i)) Z.zero places in
 let marking=Array.map(fun (place:Petri.place)->place.initial)net.Petri.places in
 let initial=Array.map(fun places->sum places marking)groups in
 if Array.exists(fun tokens->Z.gt tokens Z.one)initial then
   Status.fail Invalid_input "NUPN group initial marking is not safe";
 let predecessors=Array.make count [] in
 let unit_of=Array.make (Array.length marking) 0 in
 Array.iteri(fun u places->Array.iter(fun p->unit_of.(p)<-u)places)groups;
 let effects=Array.map(fun (tr:Petri.transition)->
   check();
   List.map(fun (p,d)->unit_of.(p),d)tr.delta |> Petri.Arcs.normalize)net.transitions in
 Array.iter(fun deltas->
   let sources=List.filter_map(fun (unit,delta)->if Z.sign delta<0 then Some unit else None)deltas in
   List.iter(fun (unit,delta)->if Z.sign delta>0 then
     predecessors.(unit)<-sources::predecessors.(unit))deltas)effects;
 Array.iteri(fun unit incoming->if incoming<>[] then begin
   (* Grow a candidate bound around an increasing unit by adding the units
      that lose tokens when it gains them. Check the bound on the original net. *)
   let seen=Array.make count false and pending=Queue.create() in
   let add u=if not seen.(u) then (seen.(u)<-true;Queue.add u pending) in
   let tokens=ref Z.zero in
   add unit;
   while not(Queue.is_empty pending) do
     check();
     let u=Queue.take pending in
     tokens:=Z.add !tokens initial.(u);
     List.iter(List.iter add)predecessors.(u)
   done;
   let nonincreasing deltas=
     List.fold_left(fun acc (u,delta)->if seen.(u) then Z.add acc delta else acc)Z.zero deltas
     |> Z.sign |> fun sign->sign<=0 in
   if Z.gt !tokens Z.one || not(Array.for_all nonincreasing effects) then
     Status.fail Unsupported "NUPN unit safety needs a stronger invariant certificate"
 end)predecessors

let groups ?(check=(fun()->())) ?(certificate=false) net =
 let tool=List.find_opt(fun n->try Xml.attr "tool" n="nupn" with _->false) net.Petri.metadata in
 let tool=match tool with Some n->n | None->Status.fail Unsupported "NUPN metadata absent" in
 let structure=Xml.one "structure" tool in
 let nodes=Hashtbl.create 32 in
 let place_index=Hashtbl.create (Array.length net.Petri.places) in
 Array.iteri(fun i (p:Petri.place)->Hashtbl.add place_index p.id i)net.places;
 List.iter(fun n->
  if Xml.tag n<>"unit" then Status.fail Invalid_input "unknown NUPN structure member";
  let id=Xml.attr "id" n in if Hashtbl.mem nodes id then Status.fail Invalid_input "duplicate NUPN unit";
  let places=Xml.text(Xml.one "places" n) |> words |> List.map(fun id->match Hashtbl.find_opt place_index id with Some i->i | None->Status.fail Invalid_input ("unknown place "^id)) in
  let subunits=Xml.text(Xml.one "subunits" n) |> words in Hashtbl.add nodes id (places,subunits)) (Xml.elements structure);
 let visited=Hashtbl.create 32 and place_seen=Hashtbl.create 32 in
 let rec walk id =
  if Hashtbl.mem visited id then Status.fail Invalid_input "NUPN cycle or shared subunit";
  Hashtbl.add visited id ();
  let places,children=match Hashtbl.find_opt nodes id with Some n->n | None->Status.fail Invalid_input "unknown NUPN subunit" in
  List.iter(fun i->if Hashtbl.mem place_seen i then Status.fail Invalid_input "duplicate NUPN place";Hashtbl.add place_seen i()) places;
  (if places=[] then [] else [Array.of_list places]) @ List.concat_map walk children in
 let groups=walk(Xml.attr "root" structure) in
 if Hashtbl.length visited<>Hashtbl.length nodes || Hashtbl.length place_seen<>Array.length net.places then Status.fail Invalid_input "incomplete NUPN structure";
 (try if int_of_string(Xml.attr "units" structure)<>Hashtbl.length nodes then Status.fail Invalid_input "NUPN unit count mismatch" with Failure _->Status.fail Invalid_input "invalid NUPN unit count");
 if certificate then certify ~check net groups;
 groups
