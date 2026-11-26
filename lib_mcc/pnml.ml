open Status

type transition_arcs = {
  id : string;
  mutable pre : Petri.Arcs.arcs;
  mutable post : Petri.Arcs.arcs;
}

let parse path =
  let ids=Hashtbl.create 128 and places=ref [] and transitions=ref [] and arcs=ref [] and metadata=ref [] and references=ref [] in
  let pidx=Hashtbl.create 128 and tidx=Hashtbl.create 128 in
  let find_arc source target =
    match Hashtbl.find_opt pidx source with
    | Some place -> Option.map (fun tr -> place,tr,true) (Hashtbl.find_opt tidx target)
    | None ->
      match Hashtbl.find_opt tidx source with
      | None -> None
      | Some tr -> Option.map (fun place -> place,tr,false) (Hashtbl.find_opt pidx target)
  in
  let add_arc (place,tr,input) weight =
    if input then tr.pre<-(place,weight)::tr.pre else tr.post<-(place,weight)::tr.post in
  let unique node=let id=Xml.attr "id" node in
    if id="" || Hashtbl.mem ids id then fail Invalid_input ("duplicate/empty PNML identifier "^id);
    Hashtbl.add ids id (); id in
  let number ?(positive=false) node =
    let value=try Z.of_string (Xml.text (Xml.one "text" node)) with Invalid_argument _->fail Invalid_input "invalid integer" in
    if Z.sign value<0 || positive && Z.sign value=0 then fail Invalid_input "invalid marking/weight"; value in
  let validate node allowed = List.iter (fun x->if not(List.mem (Xml.tag x) allowed) then
    fail Unsupported ("PNML element "^Xml.tag x)) (Xml.elements node) in
  let walk n = match Xml.tag n with
  | "net" | "page" -> ignore(unique n)
  | "place" ->
    let id=unique n in validate n ["name";"initialMarking";"graphics";"toolspecific"];
    let initial=match Xml.optional "initialMarking" n with None->Z.zero | Some x->number x in
    Hashtbl.add pidx id (Hashtbl.length pidx);
    places:=({Petri.id;initial}:Petri.place)::!places;
    metadata:=Xml.named "toolspecific" n @ !metadata
  | "transition" ->
    let id=unique n in validate n ["name";"graphics";"toolspecific"];
    let transition={id;pre=[];post=[]} in
    Hashtbl.add tidx id transition;
    transitions:=transition::!transitions;metadata:=Xml.named "toolspecific" n @ !metadata
  | "arc" ->
    ignore(unique n);validate n ["name";"inscription";"graphics";"toolspecific"];
    let w=match Xml.optional "inscription" n with None->Z.one | Some x->number ~positive:true x in
    let source=Xml.attr "source" n and target=Xml.attr "target" n in
    (match find_arc source target with
     | Some arc -> add_arc arc w
     | None -> arcs:=(source,target,w)::!arcs);
    metadata:=Xml.named "toolspecific" n @ !metadata
  | "referencePlace" | "referenceTransition" as kind ->
    let id=unique n in validate n ["name";"graphics";"toolspecific"];
    references:=(id,Xml.attr "ref" n,kind)::!references
  | "toolspecific" -> metadata:=n::!metadata
  | "name" | "graphics" -> ()
  | tag -> fail Unsupported ("PNML element "^tag) in
  let rec in_net = function
    | ["net";"pnml"] -> true
    | "page"::parents -> in_net parents
    | _ -> false in
  let pt_net=ref false in
  let on_start parents name attrs =
    if parents=["pnml"] && name="net" then
      pt_net := List.assoc_opt ("","type") attrs=Some "http://www.pnml.org/version-2009/grammar/ptnet"
  in
  (* Consume page declarations as they finish so the XML tree never owns all
     arc and transition nodes at the same time. *)
  let keep_child parents node =
    if in_net parents then begin
      if !pt_net && Xml.tag node<>"#text" then walk node;
      false
    end else true in
  let root=Xml.load ~on_start ~keep_child path in
  if Xml.tag root<>"pnml" then fail Invalid_input "expected pnml";
  let net=Xml.one "net" root in
  if Xml.attr "type" net<>"http://www.pnml.org/version-2009/grammar/ptnet" then
    fail Unsupported "colored or unknown net type; a verified P/T conversion is required";
  walk net;
  Hashtbl.reset ids;
  let places=Array.of_list(List.rev !places) in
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
    match find_arc s d with
    | Some arc -> add_arc arc w
    | None -> fail Invalid_input ("invalid arc "^s^" -> "^d)) !arcs;
  arcs:=[];
  Hashtbl.reset tidx;
  let transitions=Array.map(fun tr->
    let pre=tr.pre and post=tr.post in
    tr.pre<-[];tr.post<-[];
    Petri.Arcs.transition tr.id pre post) (Array.of_list(List.rev !transitions)) in
  {Petri.places;transitions;metadata=List.rev !metadata}
