(* Exact connected-product decomposition over the original places and all
   original arcs of transitions that have not been certified dead. *)
type problem_id = int

let global_component = -1
let disabled_component = -2

type independence_certificate = {
  place_component : int array;
  transition_component : int array;
  component_count : int;
  has_global_stutter : bool;
}

type component = {
  id : problem_id;
  net : Petri.t;
  original_places : int array;
  original_transitions : int array;
}

type decomposition = {
  parent : problem_id;
  children : component array;
  certificate : independence_certificate;
  disabled_transitions : string list;
}

let certify_supports ~check ~places ~disabled supports =
  let parent = Array.init places Fun.id and size = Array.make places 1 in
  let rec root i =
    if parent.(i) = i then i else begin
      let r = root parent.(i) in parent.(i) <- r; r
    end in
  let join a b =
    let a = root a and b = root b in
    if a <> b then begin
      let a,b = if size.(a) >= size.(b) then a,b else b,a in
      parent.(b) <- a; size.(a) <- size.(a) + size.(b)
    end in
  let supports = Array.mapi(fun i support->if disabled i then [] else support)supports in
  Array.iter (function [] -> () | first::rest -> List.iter (join first) rest) supports;
  let roots = Hashtbl.create places in
  let component_of_root r = match Hashtbl.find_opt roots r with
    | Some c -> c
    | None -> let c = Hashtbl.length roots in Hashtbl.add roots r c; c in
  let place_component = Array.init places (fun i -> component_of_root (root i)) in
  let has_global_stutter = ref false in
  let transition_component = Array.mapi (fun i support ->
    check();
    if disabled i then disabled_component else match support with
    | [] -> has_global_stutter := true; global_component
    | p::_ ->
      let c = place_component.(p) in
      if List.exists (fun q -> place_component.(q) <> c) support then
        invalid_arg "Problem_graph: cross-component transition in certificate";
      c) supports in
  {place_component; transition_component;
   component_count=Hashtbl.length roots;has_global_stutter= !has_global_stutter}

let certify_independence ?(disabled=fun _->false) ~check (net:Petri.t) =
  let supports=Array.map(fun (tr:Petri.transition)->
    check();List.map fst tr.pre @ List.map fst tr.post)net.transitions in
  certify_supports ~check ~places:(Array.length net.places) ~disabled supports

let verify_certificate ?(disabled=fun _->false) ~check (net:Petri.t) certificate =
  if Array.length certificate.place_component<>Array.length net.places
     || Array.length certificate.transition_component<>Array.length net.transitions
     || certificate.component_count<0 then false else
  let valid=ref true and stutter=ref false in
  Array.iter(fun component->if component<0 || component>=certificate.component_count then valid:=false)
    certificate.place_component;
  Array.iteri(fun i (transition:Petri.transition)->
    check();
    let assigned=certificate.transition_component.(i) in
    if disabled i then begin
      if assigned<>disabled_component then valid:=false
    end else
      match List.map fst transition.pre @ List.map fst transition.post with
      | [] when assigned=global_component -> stutter:=true
      | (_::_ as support) when assigned>=0 && assigned<certificate.component_count ->
        if List.exists(fun place->certificate.place_component.(place)<>assigned)support then valid:=false
      | _->valid:=false
  )net.transitions;
  !valid && !stutter=certificate.has_global_stutter

let decompose_with_disabled ~check ~more_than (net : Petri.t) disabled_transitions =
  let disabled=match disabled_transitions with
    | [] -> fun _->false
    | ids ->
      let index=Petri_reduction.Engine.index (List.map(fun id->id,())ids) in
      fun i->Hashtbl.mem index net.transitions.(i).id in
  let certificate = certify_independence ~disabled ~check net in
  if not(verify_certificate ~disabled ~check net certificate) then
    invalid_arg "Problem_graph.decompose: invalid independence certificate";
  if certificate.component_count<=more_than then None else
  let places_by = Array.make certificate.component_count []
  and transitions_by = Array.make certificate.component_count [] in
  Array.iteri (fun i c -> places_by.(c) <- i :: places_by.(c)) certificate.place_component;
  Array.iteri (fun i c -> if c >= 0 then transitions_by.(c) <- i :: transitions_by.(c))
    certificate.transition_component;
  let place_map = Array.make (Array.length net.places) (-1) in
  let children = Array.mapi (fun id places ->
    let places = Array.of_list (List.rev places)
    and transitions = Array.of_list (List.rev transitions_by.(id)) in
    check();
    Array.iteri (fun local original -> place_map.(original) <- local) places;
    let local_transitions = Array.map (fun original ->
      let tr = net.transitions.(original) in
      let arcs xs = List.map (fun (p,w) ->
        let q = place_map.(p) in
        if q<0 || certificate.place_component.(p)<>id then
          invalid_arg "Problem_graph: certificate omitted transition support";
        q,w) xs in
      Petri.Arcs.transition tr.id (arcs tr.pre) (arcs tr.post)) transitions in
    {id;net={Petri.places=Array.map (fun p -> net.places.(p)) places;
      transitions=local_transitions;metadata=[]};original_places=places;
      original_transitions=transitions}) places_by in
  Some {parent=0;children;certificate;disabled_transitions}

let decompose ~check net = decompose_with_disabled ~check ~more_than:1 net []

let decompose_after_reduction ?(more_than=1) ?(workers=1) ?(constant_guards=false) ~check net =
  let original=Petri.reduction_net net in
  let disabled=lazy(Petri_reduction.Engine.certified_disabled_transitions ~workers ~check original) in
  let disabled_product () =
    match Lazy.force disabled with
    | [] -> None
    | disabled -> decompose_with_disabled ~check ~more_than net disabled in
  if not constant_guards then disabled_product () else
  let constants=Petri_reduction.Constants.find ~check original in
  match constants.values with
  | [] -> disabled_product ()
  | values ->
    let constant=Array.make (Array.length net.Petri.places) false in
    List.iter(fun (place,_)->constant.(place)<-true)values;
    let keep (place,_)=not constant.(place) in
    let transitions=Array.map(fun (tr:Petri.transition)->
      check();
      Petri.Arcs.transition tr.id (List.filter keep tr.pre) (List.filter keep tr.post))net.transitions in
    let disabled=if constants.disabled_transitions=[] then [] else Lazy.force disabled in
    (* Retain constant places for token metrics and retain every live firing
       label, including events that become unconditional self-loops. *)
    match decompose_with_disabled ~check ~more_than {net with transitions} disabled with
    | Some _ as product -> product
    | None -> disabled_product ()
