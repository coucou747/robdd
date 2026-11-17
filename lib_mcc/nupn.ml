let words text=String.split_on_char ' ' (String.map(fun c->if c='\n' || c='\t' || c='\r' then ' ' else c) text) |> List.filter((<>)"")
let groups ?(certificate=false) net =
 let tool=List.find_opt(fun n->try Xml.attr "tool" n="nupn" with _->false) net.Petri.metadata in
 let tool=match tool with Some n->n | None->Status.fail Unsupported "NUPN metadata absent" in
 let structure=Xml.one "structure" tool in
 let nodes=Hashtbl.create 32 in
 List.iter(fun n->
  if Xml.tag n<>"unit" then Status.fail Invalid_input "unknown NUPN structure member";
  let id=Xml.attr "id" n in if Hashtbl.mem nodes id then Status.fail Invalid_input "duplicate NUPN unit";
  let places=Xml.text(Xml.one "places" n) |> words |> List.map(Petri.place_index net) in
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
 if certificate then List.iter(fun group->
  let sum fn=Array.fold_left(fun acc i->Z.add acc (fn i)) Z.zero group in
  if Z.gt (sum(fun i->net.places.(i).initial)) Z.one then Status.fail Invalid_input "NUPN group initial marking is not safe";
  Array.iter(fun (tr:Petri.transition)->
   if Z.gt (sum(fun i->tr.post.(i))) (sum(fun i->tr.pre.(i))) then Status.fail Unsupported "NUPN unit safety needs a stronger invariant certificate")net.transitions) groups;
 groups
