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

let index pairs =
  let table=Hashtbl.create (List.length pairs) in
  List.iter(fun (id,value)->Hashtbl.add table id value)pairs;
  table

let project net retained =
  if List.length retained=Array.length net.Net.places then net else begin
    let positions=Array.make (Array.length net.places) (-1) in
    List.iteri(fun i old->positions.(old)<-i)retained;
    let reindex arcs=List.filter_map(fun (i,w)->
      let j=positions.(i) in if j<0 then None else Some(j,w))arcs in
    {Net.places=Array.of_list(List.map(fun i->net.places.(i))retained);
     transitions=Array.map(fun (tr:Net.transition)->
       {tr with pre=reindex tr.pre;post=reindex tr.post;delta=reindex tr.delta})net.transitions}
  end

let reduce_once ~check (net : Net.t) =
  let constants=Constants.find ~check net in
  let fixed=index constants.values in
  let disabled=index(List.map(fun i->i,())constants.disabled_transitions) in
  let retained_places=List.init(Array.length net.places)Fun.id |> List.filter(fun i->not(Hashtbl.mem fixed i)) in
  let transitions=Array.to_list net.transitions |> List.filteri(fun i _->not(Hashtbl.mem disabled i)) |> Array.of_list in
  let projected=project {net with transitions} retained_places in
  let duplicates=Duplicates.find projected (Incidence.make projected) in
  let representatives classes count =
    let reps=Array.init count Fun.id in
    List.iter(fun members->Array.iter(fun i->reps.(i)<-members.(0))members)classes;
    reps in
  let place_reps=representatives duplicates.places (Array.length projected.places) in
  let retained_places=List.init(Array.length projected.places)Fun.id |> List.filter(fun i->place_reps.(i)=i) in
  let place_aliases=List.filter_map(fun i->if place_reps.(i)=i then None else
    Some(projected.places.(i).id,projected.places.(place_reps.(i)).id))
    (List.init(Array.length projected.places)Fun.id) in
  let after_places=project projected retained_places in
  let transition_duplicates=if after_places==projected then duplicates
    else Duplicates.find after_places (Incidence.make after_places) in
  let transition_reps=representatives transition_duplicates.transitions (Array.length after_places.transitions) in
  let transition_aliases=List.filter_map(fun i->if transition_reps.(i)=i then None else
    Some(after_places.transitions.(i).id,after_places.transitions.(transition_reps.(i)).id))
    (List.init(Array.length after_places.transitions)Fun.id) in
  let reduced={after_places with transitions=Array.to_list after_places.transitions
    |> List.filteri(fun i _->transition_reps.(i)=i) |> Array.of_list} in
  let constant_map=List.map(fun(i,value)->net.places.(i).id,value)constants.values in
  let disabled_ids=List.map(fun i->net.transitions.(i).id)constants.disabled_transitions in
  reduced,constant_map,place_aliases,disabled_ids,transition_aliases

let normalize ?(check=ignore) (net : Net.t) =
  let place_targets=ref(List.map(fun (p:Net.place)->p.id,Place p.id)(Array.to_list net.places)) in
  let transition_targets=ref(List.map(fun (t:Net.transition)->t.id,Transition t.id)(Array.to_list net.transitions)) in
  let rec loop current =
    check ();
    let reduced,constants,place_aliases,disabled,transition_aliases=reduce_once ~check current in
    let constants=index constants and place_aliases=index place_aliases
    and disabled=index(List.map(fun id->id,())disabled) and transition_aliases=index transition_aliases in
    place_targets:=List.map(fun (id,target)->match target with
      | Constant _->id,target
      | Place current_id->match Hashtbl.find_opt constants current_id with
        | Some value->id,Constant value
        | None->id,Place(Option.value ~default:current_id(Hashtbl.find_opt place_aliases current_id)))!place_targets;
    transition_targets:=List.map(fun (id,target)->match target with
      | Disabled->id,Disabled
      | Transition current_id->if Hashtbl.mem disabled current_id then id,Disabled else
        id,Transition(Option.value ~default:current_id(Hashtbl.find_opt transition_aliases current_id)))!transition_targets;
    if Array.length reduced.places=Array.length current.places
       && Array.length reduced.transitions=Array.length current.transitions then reduced
    else loop reduced in
  let reduced=loop net in
  let constant_places=List.filter_map(fun(id,target)->match target with Constant value->Some(id,value)|_->None)!place_targets in
  let place_aliases=List.filter_map(fun(id,target)->match target with Place representative when id<>representative->Some(id,representative)|_->None)!place_targets in
  let transition_aliases=List.filter_map(fun(id,target)->match target with Transition representative when id<>representative->Some(id,representative)|_->None)!transition_targets in
  let disabled_transitions=List.filter_map(fun(id,target)->match target with Disabled->Some id|_->None)!transition_targets in
  reduced,{Properties.constant_places;place_aliases;transition_aliases;disabled_transitions}

let certified_disabled_transitions ~check net =
  let constants=Constants.find ~check net in
  if constants.disabled_transitions=[] then []
  else
    let _,mapping=normalize ~check net in
    mapping.disabled_transitions

let reduce ?(check=(fun () -> ())) ?(workers=1) net =
  Net.validate net;
  check ();
  let incidence = Incidence.make net in
  let analyze () =
    let constants=Constants.find ~check net in
    let duplicates=Duplicates.find net incidence in
    constants,duplicates in
  let invariants,(constants,duplicates),(reduced_net,property_mapping) =
    if workers=1 || Array.length net.places+Array.length net.transitions<1024 then begin
      let structural=analyze () in
      check ();
      let invariants=Invariants.find ~check incidence in
      invariants,structural,normalize ~check net
    end else begin
      let invariants=ref None and constants=ref None and duplicates=ref None
      and normalized=ref None in
      (* Normalization allocates another incidence matrix. On very large
         inputs run it after the other passes have released their scratch. *)
      let parallel_normalize=Array.length net.transitions<100_000 in
      Mcc_domains.iter ~workers (if parallel_normalize then 4 else 3) (function
        (* Keep Apron on the calling domain. The other passes use only
           immutable input and their own OCaml scratch structures. *)
        | 0->invariants:=Some(Invariants.find ~check incidence)
        | 1->duplicates:=Some(Duplicates.find net incidence)
        | 2->constants:=Some(Constants.find ~check net)
        | _->normalized:=Some(normalize ~check net));
      let normalized=match !normalized with Some normalized->normalized | None->normalize ~check net in
      Option.get !invariants,(Option.get !constants,Option.get !duplicates),normalized
    end in
  let groups = Agglomeration.find net invariants in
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
