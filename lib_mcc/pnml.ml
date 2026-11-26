open Status
let parse path =
  let root=Xml.load path in
  if Xml.tag root<>"pnml" then fail Invalid_input "expected pnml";
  let net=Xml.one "net" root in
  if Xml.attr "type" net<>"http://www.pnml.org/version-2009/grammar/ptnet" then
    fail Unsupported "colored or unknown net type; a verified P/T conversion is required";
  let ids=Hashtbl.create 128 and places=ref [] and transitions=ref [] and arcs=ref [] and metadata=ref [] and references=ref [] in
  let unique node=let id=Xml.attr "id" node in
    if id="" || Hashtbl.mem ids id then fail Invalid_input ("duplicate/empty PNML identifier "^id);
    Hashtbl.add ids id (); id in
  let number ?(positive=false) node =
    let value=try Z.of_string (Xml.text (Xml.one "text" node)) with Invalid_argument _->fail Invalid_input "invalid integer" in
    if Z.sign value<0 || positive && Z.sign value=0 then fail Invalid_input "invalid marking/weight"; value in
  let validate node allowed = List.iter (fun x->if not(List.mem (Xml.tag x) allowed) then
    fail Unsupported ("PNML element "^Xml.tag x)) (Xml.elements node) in
  let rec walk n = match Xml.tag n with
  | "net" | "page" -> ignore(unique n); List.iter walk (Xml.elements n)
  | "place" ->
    let id=unique n in validate n ["name";"initialMarking";"graphics";"toolspecific"];
    let initial=match Xml.optional "initialMarking" n with None->Z.zero | Some x->number x in
    places:=({Petri.id;initial}:Petri.place)::!places;
    metadata:=Xml.named "toolspecific" n @ !metadata
  | "transition" ->
    let id=unique n in validate n ["name";"graphics";"toolspecific"];
    transitions:=id::!transitions;metadata:=Xml.named "toolspecific" n @ !metadata
  | "arc" ->
    ignore(unique n);validate n ["name";"inscription";"graphics";"toolspecific"];
    let w=match Xml.optional "inscription" n with None->Z.one | Some x->number ~positive:true x in
    arcs:=(Xml.attr "source" n,Xml.attr "target" n,w)::!arcs;
    metadata:=Xml.named "toolspecific" n @ !metadata
  | "referencePlace" | "referenceTransition" as kind ->
    let id=unique n in validate n ["name";"graphics";"toolspecific"];
    references:=(id,Xml.attr "ref" n,kind)::!references
  | "toolspecific" -> metadata:=n::!metadata
  | "name" | "graphics" -> ()
  | tag -> fail Unsupported ("PNML element "^tag) in
  walk net;
  let places=Array.of_list(List.rev !places) in
  let transition_ids=Array.of_list(List.rev !transitions) in
  let pre=Array.make (Array.length transition_ids) [] and post=Array.make (Array.length transition_ids) [] in
  let pidx=Hashtbl.create 128 and tidx=Hashtbl.create 128 in
  Array.iteri (fun i (p:Petri.place)->Hashtbl.add pidx p.id i) places;
  Array.iteri (fun i id->Hashtbl.add tidx id i) transition_ids;
  let aliases=Hashtbl.create 16 in
  List.iter(fun (id,target,kind)->Hashtbl.add aliases id (target,kind)) !references;
  let rec resolve seen id =
    if List.mem id seen then fail Invalid_input "cyclic PNML reference";
    match Hashtbl.find_opt aliases id with
    | None->id
    | Some(target,kind)->
      let base=resolve (id::seen) target in
      if kind="referencePlace" && not(Hashtbl.mem pidx base) || kind="referenceTransition" && not(Hashtbl.mem tidx base) then fail Invalid_input ("invalid PNML reference "^id);
      base in
  List.iter(fun (id,_,_)->ignore(resolve [] id)) !references;
  List.iter (fun (s,d,w)->
    let s=resolve [] s and d=resolve [] d in
    match Hashtbl.find_opt pidx s,Hashtbl.find_opt tidx d,Hashtbl.find_opt tidx s,Hashtbl.find_opt pidx d with
    | Some p,Some t,_,_->pre.(t)<-(p,w)::pre.(t)
    | _,_,Some t,Some p->post.(t)<-(p,w)::post.(t)
    | _ -> fail Invalid_input ("invalid arc "^s^" -> "^d)) !arcs;
  let transitions=Array.mapi(fun i id->Petri.Arcs.transition id pre.(i) post.(i))transition_ids in
  {Petri.places;transitions;metadata=List.rev !metadata}
