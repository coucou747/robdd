(* Exact connected-product decomposition of a P/T net.  This deliberately
   works on the effective Petri net, before any quotienting reduction: every
   input/output arc participates in the certificate. *)
type problem_id = int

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
}

let certify_independence ~check (net : Petri.t) =
  let places = Array.length net.places in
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
  let supports = Array.map (fun (tr : Petri.transition) ->
    check();
    List.map fst tr.pre @ List.map fst tr.post
    |> List.sort_uniq Int.compare) net.transitions in
  Array.iter (function [] -> () | first::rest -> List.iter (join first) rest) supports;
  let roots = Hashtbl.create places in
  let component_of_root r = match Hashtbl.find_opt roots r with
    | Some c -> c
    | None -> let c = Hashtbl.length roots in Hashtbl.add roots r c; c in
  let place_component = Array.init places (fun i -> component_of_root (root i)) in
  let has_global_stutter = ref false in
  let transition_component = Array.map (fun support ->
    check(); match support with
    | [] -> has_global_stutter := true; -1
    | p::_ ->
      let c = place_component.(p) in
      if List.exists (fun q -> place_component.(q) <> c) support then
        invalid_arg "Problem_graph: cross-component transition in certificate";
      c) supports in
  {place_component; transition_component;
   component_count=Hashtbl.length roots;has_global_stutter= !has_global_stutter}

let verify_certificate ~check (net:Petri.t) certificate =
  if Array.length certificate.place_component<>Array.length net.places
     || Array.length certificate.transition_component<>Array.length net.transitions
     || certificate.component_count<0 then false else
  let valid=ref true and stutter=ref false in
  Array.iter(fun component->if component<0 || component>=certificate.component_count then valid:=false)
    certificate.place_component;
  Array.iteri(fun i (transition:Petri.transition)->
    check();
    let support=List.map fst transition.pre @ List.map fst transition.post
      |> List.sort_uniq Int.compare in
    let assigned=certificate.transition_component.(i) in
    match support,assigned with
    | [],-1->stutter:=true
    | [],_->valid:=false
    | first::rest,component when component>=0 && component<certificate.component_count ->
      if certificate.place_component.(first)<>component
         || List.exists(fun place->certificate.place_component.(place)<>component)rest then valid:=false
    | _->valid:=false
  )net.transitions;
  !valid && !stutter=certificate.has_global_stutter

let decompose ~check (net : Petri.t) =
  let certificate = certify_independence ~check net in
  if not(verify_certificate ~check net certificate) then
    invalid_arg "Problem_graph.decompose: invalid independence certificate";
  if certificate.component_count < 2 then None else
  let places_by = Array.make certificate.component_count []
  and transitions_by = Array.make certificate.component_count [] in
  Array.iteri (fun i c -> places_by.(c) <- i :: places_by.(c)) certificate.place_component;
  Array.iteri (fun i c -> if c >= 0 then transitions_by.(c) <- i :: transitions_by.(c))
    certificate.transition_component;
  let children = Array.mapi (fun id places ->
    let places = Array.of_list (List.rev places)
    and transitions = Array.of_list (List.rev transitions_by.(id)) in
    let place_map = Array.make (Array.length net.places) (-1) in
    Array.iteri (fun local original -> place_map.(original) <- local) places;
    let local_transitions = Array.map (fun original ->
      let tr = net.transitions.(original) in
      let arcs xs = List.map (fun (p,w) ->
        let q = place_map.(p) in
        if q < 0 then invalid_arg "Problem_graph: certificate omitted transition support";
        q,w) xs in
      Petri.Arcs.transition tr.id (arcs tr.pre) (arcs tr.post)) transitions in
    {id;net={Petri.places=Array.map (fun p -> net.places.(p)) places;
      transitions=local_transitions;metadata=[]};original_places=places;
      original_transitions=transitions}) places_by in
  Some {parent=0;children;certificate}
