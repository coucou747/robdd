type cycle = { events : int list; support : int list }

let update net marking sign event =
  List.iter(fun (p,d)->marking.(p)<-(if sign then Z.add else Z.sub)marking.(p) d)
    net.Petri.transitions.(event).delta

let discover ~check (net:Petri.t) (structure:Ltl_structure.t) =
  let initial=Petri.initial net in
  let events=net.transitions in
  let effects=Hashtbl.create 128 in
  Array.iteri(fun i (tr:Petri.transition)->
    check();
    if tr.delta<>[] then
      let peers=Option.value ~default:[] (Hashtbl.find_opt effects tr.delta) in
      if List.length peers<8 then Hashtbl.replace effects tr.delta (i::peers))events;
  let inverses=ref [] in
  Array.iteri(fun i (tr:Petri.transition)->
    check();
    if List.length !inverses<32 && Petri.enabled tr initial then begin
      if tr.delta=[] then inverses:=[i]::!inverses
      else
        let inverse=List.map(fun (p,d)->p,Z.neg d)tr.delta in
        let valid j=List.for_all(fun (p,n)->
          Z.geq (Z.add initial.(p)(Petri.delta tr p)) n)events.(j).pre in
        let peers=Option.value ~default:[] (Hashtbl.find_opt effects inverse) in
        Option.iter(fun j->inverses:=[i;j]::!inverses)(List.find_opt valid peers)
    end)events;
  (* Two firings can cancel a control exchange and transfer a resource
     between local reservoirs. Look for circuits of these transfers. *)
  let moves=Array.map(fun (tr:Petri.transition)->
    let flags,resource=List.partition(fun (p,_)->structure.paired.(p))tr.delta in
    match flags,resource with
    | [_;_],[a,da;b,db] when Z.equal da (Z.neg db) && Z.sign da<>0 ->
      let take,give=if Z.sign da<0 then a,b else b,a in
      Some(flags,take,give,Z.abs da)
    | _->None)events in
  let by_flags=Hashtbl.create 128 in
  Array.iteri (fun i move->Option.iter(fun (flags,_,_,_)->
    Hashtbl.replace by_flags flags (i::Option.value ~default:[] (Hashtbl.find_opt by_flags flags)))move)moves;
  let outgoing=Hashtbl.create 128 in
  let add_edge src dst steps =
    Hashtbl.replace outgoing src
      ((dst,steps)::Option.value ~default:[] (Hashtbl.find_opt outgoing src)) in
  Array.iteri(fun i (ev:Petri.transition)->
    check();
    match ev.delta with
    | [a,da;b,db] when Z.equal da (Z.neg db)->
      let src,dst=if Z.sign da<0 then a,b else b,a in
      let weight=Z.abs da in
      add_edge (src,-1,weight) (dst,-1,weight) [i]
    | _->())events;
  Array.iteri(fun i move->
    check();
    Option.iter(fun (flags,src,reservoir,weight)->
      let opposite=List.map(fun (p,d)->p,Z.neg d)flags in
      let peers=Option.value ~default:[] (Hashtbl.find_opt by_flags opposite) in
      List.take 64 peers |> List.iter(fun j->
        let _,next_reservoir,dst,next_weight=Option.get moves.(j) in
        if Z.equal weight next_weight then begin
          let key=src,reservoir,weight and target=dst,next_reservoir,weight in
          add_edge key target [i;j]
        end))move)moves;
  let validate path =
    let marking=Array.copy initial in
    let support=List.concat_map(fun i->Petri.Arcs.touched events.(i))path
      |>List.sort_uniq Int.compare in
    if List.for_all(fun i->
      check();Petri.enabled events.(i) marking && (update net marking true i;true))path &&
       List.for_all(fun p->Z.equal marking.(p) initial.(p))support
    then Some {events=path;support} else None in
  let find ((start,reservoir,weight) as origin) =
    let enabled value event=List.for_all(fun (p,n)->Z.geq(value p)n)events.(event).pre in
    let token loc p=
      let dst,space,_=loc in
      let at place n=if p=place then n else Z.zero in
      Z.add initial.(p) (Z.sub (Z.add (at reservoir weight) (at dst weight))
        (Z.add (at start weight) (at space weight))) in
    let seen=Hashtbl.create 64 and pending=Queue.create() in
    Hashtbl.add seen origin ();Queue.add(origin,[],0)pending;
    let exception Found of int list in
    try
      while not(Queue.is_empty pending) && Hashtbl.length seen<512 do
        check();
        let loc,path,depth=Queue.take pending in
        if depth<4 then
          List.iter(fun (target,steps)->
            let rec executable value = function
              | []->true
              | i::rest->enabled value i &&
                executable (fun p->Z.add(value p)(Petri.delta events.(i) p)) rest in
            if executable (token loc) steps then begin
              let path=List.rev_append steps path in
              if target=origin then raise(Found(List.rev path))
              else if not(Hashtbl.mem seen target) && Hashtbl.length seen<512 then begin
                Hashtbl.add seen target ();Queue.add(target,path,depth+1)pending
              end
            end)(Option.value ~default:[] (Hashtbl.find_opt outgoing loc))
      done;None
    with Found path->Some path in
  let covered=Hashtbl.create 32 in
  let collect cycles path =
    match validate path with
    | Some cycle when not(Hashtbl.mem covered cycle.support)->
      Hashtbl.add covered cycle.support ();cycle::cycles
    | _->cycles in
  let initial_cycles=List.fold_left collect [] (List.rev !inverses) in
  let origins=Hashtbl.to_seq_keys outgoing |> List.of_seq |> List.sort compare in
  let rec search remaining count cycles = function
    | _ when remaining=0 || count>=32->List.rev cycles
    | []->List.rev cycles
    | origin::rest->
      let next=match find origin with None->cycles | Some path->collect cycles path in
      search (remaining-1) (if next==cycles then count else count+1) next rest in
  search 192 (List.length initial_cycles) initial_cycles origins
