(* Numeric coordinates only propose symmetries. Each generator is checked
   against the initial marking and the complete weighted incidence. *)
type group = { generators : int array list; permutations : int array list }

(* A cyclic subgroup of a certified family also preserves synchronizing
   arcs. Its explicit orbit and stabilizer fit without enumerating S_n. *)
let coupled_population ~check (net:Petri.t) =
  let observed=Array.make (Array.length net.places) false in
  let candidates=Symmetry.detect_coupled_cycles ~check ~observed net in
  match List.find_opt(fun (size,_)->size>=3 && size<=120)candidates with
  | None->None
  | Some(size,generator)->
    let identity=Array.init (Array.length net.places) Fun.id in
    let rec powers current count seen =
      check();
      let next=Array.map (Array.get generator) current in
      if next=identity then Some(List.rev (current::seen))
      else if count=size then None
      else powers next (count+1) (current::seen) in
    Option.map(fun permutations->{generators=[generator];permutations})(powers identity 1 [])

let rename permutation arcs =
  List.map (fun (place,weight)->permutation.(place),weight) arcs |> List.sort compare

let detect ~check ~prefer_axes (net:Petri.t) =
  let names=Array.map(fun (place:Petri.place)->place.id)net.places in
  let split numeric name =
    let tail,prefix=List.fold_left(fun (tail,prefix) part->
      if prefix=[] && numeric part then part::tail,prefix else tail,part::prefix)
      ([],[]) (List.rev(String.split_on_char '_' name)) in
    prefix,Array.of_list tail in
  let parts=Array.map (split (fun part->Option.is_some(int_of_string_opt part))) names in
  let dimensions=Array.fold_left(fun n (_,coords)->min n (Array.length coords)) max_int parts in
  if dimensions<2 || dimensions>5 ||
     not(Array.for_all(fun (prefix,coords)->prefix<>[] && Array.length coords=dimensions)parts)
  then None else
  let coordinates=Array.map(fun (_,coords)->Array.map int_of_string coords)parts in
  let domains=Array.init dimensions(fun axis->
    Array.to_list coordinates |> List.map(fun values->values.(axis)) |> List.sort_uniq Int.compare) in
  if Array.exists(fun domain->List.length domain<2)domains then None else
  let initial=Petri.initial net in
  let edges=Hashtbl.create (Array.length net.transitions) and labels=Hashtbl.create (Array.length names) in
  Array.iteri(fun i name->Hashtbl.add labels name i)names;
  let multiplicity incidence=Option.value ~default:0 (Hashtbl.find_opt edges incidence) in
  Array.iter(fun (tr:Petri.transition)->
    let incidence=tr.pre,tr.post in
    Hashtbl.replace edges incidence (multiplicity incidence+1))net.transitions;
  let propose transform =
    let permutation=Array.mapi(fun place (prefix,_)->
      check();
      let prefix,coords=transform prefix coordinates.(place) in
      let label=String.concat "_" (prefix @ List.map string_of_int (Array.to_list coords)) in
      Option.value ~default:(-1) (Hashtbl.find_opt labels label))parts in
    let used=Array.make (Array.length names) false in
    let bijective=Array.for_all2(fun p q->
      if q<0 || used.(q) || not(Z.equal initial.(p) initial.(q)) then false
      else begin used.(q)<-true;true end)(Array.init (Array.length names) Fun.id)permutation in
    if bijective && permutation<>Array.init (Array.length names) Fun.id &&
       Array.for_all(fun (tr:Petri.transition)->
         check();
         multiplicity (rename permutation tr.pre,rename permutation tr.post)
         =multiplicity (tr.pre,tr.post))net.transitions
    then Some permutation else None in
  let translations=Array.to_list(Array.mapi(fun axis domain->
    let successor=Hashtbl.create (List.length domain) in
    List.iter2(Hashtbl.add successor)domain (List.tl domain @ [List.hd domain]);
    propose(fun prefix coords->
      let next=Array.copy coords in
      next.(axis)<-Hashtbl.find successor coords.(axis);
      prefix,next))domains) |> List.filter_map Fun.id in
  let swaps=List.init (dimensions-1)(fun a->
    let b=a+1 in
    if domains.(a)<>domains.(b) then None else
    propose(fun prefix coords->
      let next=Array.copy coords in next.(a)<-coords.(b);next.(b)<-coords.(a);
      let rename_axis word=
        if word="d"^string_of_int(a+1) then "d"^string_of_int(b+1)
        else if word="d"^string_of_int(b+1) then "d"^string_of_int(a+1)
        else word in
      List.map rename_axis prefix,next)) |> List.filter_map Fun.id in
  let identity=Array.init (Array.length names) Fun.id in
  let extend accepted permutations generator =
    if List.length permutations=120 || List.mem generator permutations then accepted,permutations else
    let seen=Hashtbl.create 120 and pending=Queue.create () in
    let exception Large_group in
    let insert permutation=
      if not(Hashtbl.mem seen permutation) then begin
        if Hashtbl.length seen=120 then raise Large_group;
        Hashtbl.add seen permutation ();Queue.add permutation pending
      end in
    let generators=generator::accepted in
    try
      List.iter insert permutations;
      while not(Queue.is_empty pending) do
        check();
        let current=Queue.take pending in
        List.iter(fun next->insert(Array.map (Array.get next) current))generators
      done;
      generators,(Hashtbl.to_seq_keys seen |> List.of_seq)
    with Large_group->accepted,permutations in
  let candidates=if prefer_axes then swaps@translations else translations@swaps in
  let generators,permutations=List.fold_left(fun (accepted,permutations) generator->
    extend accepted permutations generator)([],[identity])candidates in
  if generators=[] then None else Some {generators=List.rev generators;permutations}

(* Adaptive bounds need only place orbits, not the explicit permutation
   group. Reuse an existing certificate or discover generators on demand. *)
let certified_place_orbits ~check ~deadline ?group ?(local_families=[]) (net:Petri.t) =
  let exception Detection_budget in
  let check_detection ()=
    check();
    if Unix.gettimeofday()>=deadline then raise Detection_budget in
  let attempt fallback f=
    try check_detection();f() with
    | Detection_budget->fallback
    | Out_of_memory->Gc.full_major();fallback in
  let check_graph_size () =
    let incidences=Array.fold_left(fun total (tr:Petri.transition)->
      check_detection();total+List.length tr.pre+List.length tr.post)0 net.transitions in
    if incidences>250_000 || Array.length net.transitions>250_000 then raise Detection_budget in
  let group=match group with
    | Some _->group
    | None->attempt None (fun()->
      check_graph_size();detect ~check:check_detection ~prefer_axes:false net) in
  let generators,local_families=match group with
    | Some group->group.generators,local_families
    | None->
      let observed=Array.make (Array.length net.places) false in
      let cycles=attempt [] (fun()->
        check_graph_size();
        Symmetry.detect_coupled_cycles ~check:check_detection ~observed net |> List.map snd) in
      let local=if local_families<>[] then local_families else
        attempt [] (fun()->check_graph_size();Symmetry.detect_local ~check:check_detection net) in
      cycles,local in
  Symmetry.place_orbits ~check ~places:(Array.length net.places)
    ~generators ~local_families

type counts = {
  markings : Z.t;
  deadlocks : Z.t;
  firings : Z.t;
  maximum_sum : Z.t;
  maximum_place : Z.t;
}

type result =
  | Complete of counts
  | Deadlock of string list * Z.t array list
  | Incomplete

type metrics = {
  mutable states : int;
  mutable examined : int;
  mutable initial_enabled : int;
  mutable initial_orbits : int;
}

let metrics () = {states=0;examined=0;initial_enabled=0;initial_orbits=0}

let explore ~check ~deadline ~limit ~stop_at_deadlock metrics group (net:Petri.t) =
  let exception Budget in
  let exception Witness of Petri.transition list in
  let check_budget ()=check();if Unix.gettimeofday()>=deadline then raise Budget in
  let initial=Petri.initial net in
  let rec add a b=match a,b with
    | [],rest | rest,[]->rest
    | (p,x)::xs,(q,y)::ys when p=q->
      let sum=Z.add x y in if Z.equal sum Z.zero then add xs ys else (p,sum)::add xs ys
    | (p,x)::xs,(q,_)::_ when p<q->(p,x)::add xs b
    | _,(q,y)::ys->(q,y)::add a ys in
  let compare_orbit maps arcs =
    List.fold_left(fun best p->let other=rename p arcs in if compare other best<0 then other else best)
      arcs maps in
  let visited=Hashtbl.create 256 and queue=Queue.create () and count=ref Z.zero and deadlocks=ref Z.zero in
  let firings=ref Z.zero and maximum_sum=ref Z.zero and maximum_place=ref Z.zero in
  let group_size=List.length group.permutations in
  let weight stabilizer=Z.of_int(group_size/List.length stabilizer) in
  let insert marking path =
    let key=compare_orbit group.permutations marking in
    if not(Hashtbl.mem visited key) then begin
      if metrics.states=limit then raise Budget;
      metrics.states<-metrics.states+1;
      Hashtbl.add visited key ();
      Queue.add (marking,path) queue
    end in
  try
    insert [] [];
    while not(Queue.is_empty queue) do
      check_budget();
      let changed,path=Queue.take queue in
      let values=Array.copy initial in
      List.iter(fun (p,delta)->values.(p)<-Z.add values.(p) delta)changed;
      let stabilizer=List.filter(fun p->rename p changed=changed)group.permutations in
      let multiplicity=weight stabilizer in
      let distinct=Hashtbl.create 64 and enabled=ref 0 in
      let at_start=metrics.examined=0 in
      Array.iteri(fun i (tr:Petri.transition)->
        if i land 63=0 then check_budget();
        if Petri.enabled tr values then begin
          incr enabled;
          let key=compare_orbit stabilizer tr.delta in
          if not(Hashtbl.mem distinct key) then Hashtbl.add distinct key tr
        end)net.transitions;
      if at_start then begin
        metrics.initial_enabled<- !enabled;
        metrics.initial_orbits<-Hashtbl.length distinct
      end;
      if !enabled=0 then begin
        if stop_at_deadlock then raise(Witness(List.rev path));
        deadlocks:=Z.add !deadlocks multiplicity
      end;
      if not stop_at_deadlock then begin
        firings:=Z.add !firings (Z.mul multiplicity (Z.of_int !enabled));
        maximum_sum:=Z.max !maximum_sum (Array.fold_left Z.add Z.zero values);
        maximum_place:=Array.fold_left Z.max !maximum_place values
      end;
      Hashtbl.iter(fun _ (tr:Petri.transition)->
        check_budget();
        insert (add changed tr.delta) (if stop_at_deadlock then tr::path else []))distinct;
      count:=Z.add !count multiplicity;
      metrics.examined<-metrics.examined+1
    done;
    Complete {markings= !count;deadlocks= !deadlocks;firings= !firings;
      maximum_sum= !maximum_sum;maximum_place= !maximum_place}
  with
  | Budget->Incomplete
  | Witness path->
    let markings,final=List.fold_left(fun (markings,marking) tr->
      let next=Petri.fire tr marking in next::markings,next)([initial],initial)path in
    if Array.exists(fun tr->Petri.enabled tr final)net.transitions then
      Status.fail Internal_error "invalid symmetry deadlock witness";
    Deadlock(List.map(fun (tr:Petri.transition)->tr.id)path,List.rev markings)
