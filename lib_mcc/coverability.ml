type marking = Z.t option array

type result = {
  maxima : Z.t option array;
  fireable : bool array;
  markings : marking list;
  expanded : int;
}

let leq left right =
  Array.for_all2 (fun a b -> match a,b with
    | Some a,Some b -> Z.leq a b
    | Some _,None | None,None -> true
    | None,Some _ -> false) left right

let equal left right = Array.for_all2 (=) left right

let fire (transition:Petri.transition) marking =
  if not (List.for_all (fun (place,needed)->match marking.(place) with
    | None->true | Some value->Z.geq value needed) transition.pre) then None
  else Some(Array.mapi(fun place value->match value with
    | None->None
    | Some value->Some(Z.add value (Petri.delta transition place)))marking)

let accelerate ancestors marking =
  let changed=ref true in
  while !changed do
    changed:=false;
    List.iter(fun ancestor->
      if leq ancestor marking then
        Array.iteri(fun place value->match ancestor.(place),value with
          | Some before,Some after when Z.gt after before ->
            marking.(place)<-None;changed:=true
          | _->())marking)ancestors
  done;
  marking

let analyze ~check (net:Petri.t) =
  let initial=Array.map(fun (place:Petri.place)->Some place.initial)net.places in
  let maxima=Array.copy initial and fireable=Array.make(Array.length net.transitions)false in
  let markings=ref [] and expanded=ref 0 in
  let pending=Stack.create() in
  Stack.push(initial,[])pending;
  while not(Stack.is_empty pending) do
    check();
    let marking,ancestors=Stack.pop pending in
    if not(List.exists(equal marking)ancestors) then begin
      incr expanded;
      markings:=Array.copy marking::!markings;
      Array.iteri(fun place value->match value,maxima.(place) with
        | None,_->maxima.(place)<-None
        | Some value,Some old when Z.gt value old->maxima.(place)<-Some value
        | _->())marking;
      let next_ancestors=marking::ancestors in
      Array.iteri(fun index (transition:Petri.transition)->
        check();
        if List.for_all(fun(place,needed)->match marking.(place) with
          | None->true|Some value->Z.geq value needed)transition.pre then begin
          fireable.(index)<-true;
          match fire transition marking with
          | None->assert false
          | Some successor->
            let successor=accelerate next_ancestors successor in
            if not(List.exists(equal successor)next_ancestors) then
              Stack.push(successor,next_ancestors)pending
        end)net.transitions
    end
  done;
  {maxima;fireable;markings=List.rev !markings;expanded= !expanded}

let maximum_sum result places =
  if places=[] then Some Z.zero
  else
    let maximum=ref Z.zero and infinite=ref false in
    List.iter(fun marking->
      let total=List.fold_left(fun total place->match marking.(place) with
        | Some value->Z.add total value
        | None->infinite:=true;total)Z.zero places in
      maximum:=Z.max !maximum total)result.markings;
    if !infinite then None else Some !maximum
