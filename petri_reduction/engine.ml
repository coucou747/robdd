type certificate =
  | Constant_place of int * Z.t
  | Duplicate_places of int array
  | Duplicate_transitions of int array
  | P_invariant of Z.t array

type t = {
  reduced_net : Net.t;
  constants : Constants.result;
  duplicates : Duplicates.t;
  invariants : Invariants.t;
  groups : Agglomeration.group list;
  equations : (int * Equations.affine) list;
  property_mapping : Properties.mapping;
  certificates : certificate list;
}

type place_target = Place of string | Constant of Z.t
type transition_target = Transition of string | Disabled

let find_assoc key fields = List.assoc_opt key fields

let reduce_once (net : Net.t) =
  let incidence=Incidence.make net in
  let constants=Constants.find net incidence in
  let constant_ids=List.map(fun(i,_)->net.Net.places.(i).id)constants.Constants.values in
  let disabled_ids=List.map(fun i->net.Net.transitions.(i).id)constants.disabled_transitions in
  let places : (int * Net.place) list=Array.to_list(Array.mapi(fun i (p : Net.place)->i,p)net.places)
    |> List.filter(fun(_, (p : Net.place))->not(List.mem p.id constant_ids)) in
  let transitions : (int * Net.transition) list=Array.to_list(Array.mapi(fun i (t : Net.transition)->i,t)net.transitions)
    |> List.filter(fun(_, (t : Net.transition))->not(List.mem t.id disabled_ids)) in
  let project_transition (old_index, (tr : Net.transition)) =
    old_index, {Net.id=tr.Net.id;
      pre=Array.of_list(List.map(fun(i,_)->tr.pre.(i))places);
      post=Array.of_list(List.map(fun(i,_)->tr.post.(i))places)} in
  let projected={Net.places=Array.of_list(List.map snd places);
    transitions=Array.of_list(List.map project_transition transitions |> List.map snd)} in
  let projected_incidence=Incidence.make projected in
  let duplicates=Duplicates.find projected projected_incidence in
  let place_representatives=Array.init(Array.length projected.places)Fun.id in
  List.iter(fun members->let rep=members.(0) in Array.iter(fun i->place_representatives.(i)<-rep)members)duplicates.places;
  let retained_places=Array.to_list(Array.init(Array.length projected.places)Fun.id)
    |> List.filter(fun i->place_representatives.(i)=i) in
  let place_aliases=List.concat_map(fun members->
    let rep=projected.places.(members.(0)).id in
    Array.to_list members |> List.filter_map(fun i->if i=members.(0) then None else Some(projected.places.(i).id,rep))
  )duplicates.places in
  let reduced_places=Array.of_list(List.map(fun i->projected.places.(i))retained_places) in
  let transitions_after_places=Array.map(fun (tr:Net.transition)->
    {tr with pre=Array.of_list(List.map(fun i->tr.pre.(i))retained_places);
             post=Array.of_list(List.map(fun i->tr.post.(i))retained_places)})projected.transitions in
  let after_places={Net.places=reduced_places;transitions=transitions_after_places} in
  let after_incidence=Incidence.make after_places in
  let transition_duplicates=Duplicates.find after_places after_incidence in
  let transition_representatives=Array.init(Array.length after_places.transitions)Fun.id in
  List.iter(fun members->let rep=members.(0) in Array.iter(fun i->transition_representatives.(i)<-rep)members)transition_duplicates.transitions;
  let transition_aliases=List.concat_map(fun members->
    let rep=after_places.transitions.(members.(0)).id in
    Array.to_list members |> List.filter_map(fun i->if i=members.(0) then None else Some(after_places.transitions.(i).id,rep))
  )transition_duplicates.transitions in
  let reduced_transitions=Array.to_list(Array.init(Array.length after_places.transitions)Fun.id)
    |> List.filter(fun i->transition_representatives.(i)=i)
    |> List.map(fun i->after_places.transitions.(i)) |> Array.of_list in
  let reduced={Net.places=reduced_places;transitions=reduced_transitions} in
  let constant_map=List.map(fun(i,value)->net.places.(i).id,value)constants.values in
  (reduced,constant_map,place_aliases,disabled_ids,transition_aliases)

let normalize (net : Net.t) =
  let place_targets=ref(List.map(fun (p:Net.place)->p.id,Place p.id)(Array.to_list net.places)) in
  let transition_targets=ref(List.map(fun (t:Net.transition)->t.id,Transition t.id)(Array.to_list net.transitions)) in
  let rec loop current =
    let reduced,constants,place_aliases,disabled,transition_aliases=reduce_once current in
    place_targets:=List.map(fun (id,target)->match target with
      | Constant _->id,target
      | Place current_id->match List.assoc_opt current_id constants with
        | Some value->id,Constant value
        | None->id,Place(Option.value ~default:current_id(List.assoc_opt current_id place_aliases)))!place_targets;
    transition_targets:=List.map(fun (id,target)->match target with
      | Disabled->id,Disabled
      | Transition current_id->if List.mem current_id disabled then id,Disabled else
        id,Transition(Option.value ~default:current_id(List.assoc_opt current_id transition_aliases)))!transition_targets;
    if Array.length reduced.places=Array.length current.places
       && Array.length reduced.transitions=Array.length current.transitions then reduced
    else loop reduced in
  let reduced=loop net in
  let constant_places=List.filter_map(fun(id,target)->match target with Constant value->Some(id,value)|_->None)!place_targets in
  let place_aliases=List.filter_map(fun(id,target)->match target with Place representative when id<>representative->Some(id,representative)|_->None)!place_targets in
  let transition_aliases=List.filter_map(fun(id,target)->match target with Transition representative when id<>representative->Some(id,representative)|_->None)!transition_targets in
  let disabled_transitions=List.filter_map(fun(id,target)->match target with Disabled->Some id|_->None)!transition_targets in
  reduced,{Properties.constant_places;place_aliases;transition_aliases;disabled_transitions}

let reduce ?(check=(fun () -> ())) net =
  Net.validate net;
  check ();
  let incidence = Incidence.make net in
  let constants = Constants.find net incidence in
  let duplicates = Duplicates.find net incidence in
  check ();
  let invariants = Invariants.find ~check incidence in
  let groups = Agglomeration.find net invariants in
  let reduced_net,property_mapping=normalize net in
  let equations = List.filter_map (fun group ->
    if Array.length group.Agglomeration.places < 2 then None
    else Some (group.places.(0), Equations.reconstruct group group.places.(0))) groups in
  let certificates =
    List.map (fun (i, value) -> Constant_place (i, value)) constants.Constants.values
    @ List.map (fun xs -> Duplicate_places xs) duplicates.Duplicates.places
    @ List.map (fun xs -> Duplicate_transitions xs) duplicates.transitions
    @ Array.to_list (Array.map (fun vector -> P_invariant vector) invariants.nonnegative)
  in
  { reduced_net; constants; duplicates; invariants; groups; equations; property_mapping; certificates }
