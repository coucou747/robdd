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

let project ~check ~workers net retained =
  if List.length retained=Array.length net.Net.places then net else begin
    let positions=Array.make (Array.length net.places) (-1) in
    List.iteri(fun i old->positions.(old)<-i)retained;
    let reindex arcs=List.filter_map(fun (i,w)->
      let j=positions.(i) in if j<0 then None else Some(j,w))arcs in
    {Net.places=Array.of_list(List.map(fun i->net.places.(i))retained);
     transitions=Mcc_domains.init ~workers (Array.length net.transitions) (fun i->
       check();let tr=net.transitions.(i) in
       {tr with pre=reindex tr.pre;post=reindex tr.post;delta=reindex tr.delta})}
  end

let reduce_once ~check ~workers (net : Net.t) =
  let workers=if Array.length net.transitions>=1024 then workers else 1 in
  let constants=Constants.find ~check net in
  let fixed=index constants.values in
  let disabled=index(List.map(fun i->i,())constants.disabled_transitions) in
  let retained_places=List.init(Array.length net.places)Fun.id |> List.filter(fun i->not(Hashtbl.mem fixed i)) in
  let transitions=Array.to_list net.transitions |> List.filteri(fun i _->not(Hashtbl.mem disabled i)) |> Array.of_list in
  let projected=project ~check ~workers {net with transitions} retained_places in
  let duplicates=Duplicates.find ~workers projected (Incidence.make projected) in
  let representatives classes count =
    let reps=Array.init count Fun.id in
    List.iter(fun members->Array.iter(fun i->reps.(i)<-members.(0))members)classes;
    reps in
  let place_reps=representatives duplicates.places (Array.length projected.places) in
  let retained_places=List.init(Array.length projected.places)Fun.id |> List.filter(fun i->place_reps.(i)=i) in
  let place_aliases=List.filter_map(fun i->if place_reps.(i)=i then None else
    Some(projected.places.(i).id,projected.places.(place_reps.(i)).id))
    (List.init(Array.length projected.places)Fun.id) in
  let after_places=project ~check ~workers projected retained_places in
  let transition_duplicates=if after_places==projected then duplicates
    else Duplicates.find ~workers after_places (Incidence.make after_places) in
  let transition_reps=representatives transition_duplicates.transitions (Array.length after_places.transitions) in
  let transition_aliases=List.filter_map(fun i->if transition_reps.(i)=i then None else
    Some(after_places.transitions.(i).id,after_places.transitions.(transition_reps.(i)).id))
    (List.init(Array.length after_places.transitions)Fun.id) in
  let reduced={after_places with transitions=Array.to_list after_places.transitions
    |> List.filteri(fun i _->transition_reps.(i)=i) |> Array.of_list} in
  let constant_map=List.map(fun(i,value)->net.places.(i).id,value)constants.values in
  let disabled_ids=List.map(fun i->net.transitions.(i).id)constants.disabled_transitions in
  reduced,constant_map,place_aliases,disabled_ids,transition_aliases

let normalize ?(check=ignore) ?(workers=1) (net : Net.t) =
  let place_targets=Array.map(fun (p:Net.place)->p.id,Place p.id)net.places in
  let transition_targets=Array.map(fun (t:Net.transition)->t.id,Transition t.id)net.transitions in
  let place_count=Array.length place_targets in
  let target_count=place_count+Array.length transition_targets in
  let target_workers=if target_count>=4096 then workers else 1 in
  let rec loop current =
    check ();
    let reduced,constants,place_aliases,disabled,transition_aliases=reduce_once ~check ~workers current in
    let constants=index constants and place_aliases=index place_aliases
    and disabled=index(List.map(fun id->id,())disabled) and transition_aliases=index transition_aliases in
    (* Maps for the round are complete. Each original target has its own slot. *)
    Mcc_domains.iter ~workers:target_workers target_count (fun i->
      check();
      if i<place_count then begin
        let id,target=place_targets.(i) in
        match target with
        | Constant _->()
        | Place current_id->
          (match Hashtbl.find_opt constants current_id with
           | Some value->place_targets.(i)<-(id,Constant value)
           | None->Option.iter(fun representative->place_targets.(i)<-(id,Place representative))
               (Hashtbl.find_opt place_aliases current_id))
      end else begin
        let i=i-place_count in
        let id,target=transition_targets.(i) in
        match target with
        | Disabled->()
        | Transition current_id->
          if Hashtbl.mem disabled current_id then transition_targets.(i)<-(id,Disabled)
          else Option.iter(fun representative->transition_targets.(i)<-(id,Transition representative))
              (Hashtbl.find_opt transition_aliases current_id)
      end);
    if Array.length reduced.places=Array.length current.places
       && Array.length reduced.transitions=Array.length current.transitions then reduced
    else loop reduced in
  let reduced=loop net in
  let constant_places,place_aliases=Array.fold_right(fun (id,target) (constants,aliases)->
    match target with
    | Constant value->(id,value)::constants,aliases
    | Place representative when id<>representative->constants,(id,representative)::aliases
    | Place _->constants,aliases)place_targets ([],[]) in
  let transition_aliases,disabled_transitions=Array.fold_right(fun (id,target) (aliases,disabled)->
    match target with
    | Disabled->aliases,id::disabled
    | Transition representative when id<>representative->(id,representative)::aliases,disabled
    | Transition _->aliases,disabled)transition_targets ([],[]) in
  reduced,{Properties.constant_places;place_aliases;transition_aliases;disabled_transitions}

let certified_disabled_transitions ?(workers=1) ~check net =
  let constants=Constants.find ~check net in
  if constants.disabled_transitions=[] then []
  else
    let _,mapping=normalize ~check ~workers net in
    mapping.disabled_transitions

let reduce ?(check=(fun () -> ())) ?(workers=1) net =
  Net.validate net;
  check ();
  let incidence = Incidence.make net in
  let analyze () =
    let constants=Constants.find ~check net in
    let duplicates=Duplicates.find net incidence in
    constants,duplicates in
  let size=Array.length net.places+Array.length net.transitions in
  let invariants,(constants,duplicates),(reduced_net,property_mapping) =
    if workers=1 || size<1024 then begin
      let structural=analyze () in
      check ();
      let invariants=Invariants.find ~check incidence in
      invariants,structural,normalize ~check net
    end else begin
      let finish_invariants=ref None and constants=ref None and duplicates=ref None in
      Mcc_domains.iter ~workers 3 (function
        | 0->finish_invariants:=Some(Invariants.prepare_find ~check incidence)
        | 1->constants:=Some(Constants.find ~check net)
        | _->duplicates:=Some(Duplicates.find net incidence));
      (* The pivots are frozen. Use the full budget for substitutions, then
         run Apron on the calling domain. *)
      let invariants=(Option.get !finish_invariants) ~workers in
      (* Each normalization round consumes the result of the previous one.
         Its per-transition projections and duplicate scans can run in parallel. *)
      invariants,(Option.get !constants,Option.get !duplicates),normalize ~check ~workers net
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
