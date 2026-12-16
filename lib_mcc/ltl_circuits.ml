type cycle = { events : int list; support : int list }

let balanced ~check ~accept ~seed ~allowed ~required (net:Petri.t) =
  let same a b=a.Petri.pre=b.Petri.pre && a.Petri.post=b.Petri.post in
  let indices=Array.to_list(Array.mapi(fun i tr->i,tr)net.transitions)
    |>List.filter(fun (i,_)->allowed i)
    |>List.sort_uniq(fun (_,a) (_,b)->
      if same a b then 0 else compare (a.Petri.pre,a.Petri.post)(b.Petri.pre,b.Petri.post))
    |>Array.of_list in
  let places=Array.mapi(fun i (p:Petri.place)->{p with initial=seed.(i)})net.places in
  let cycle_net={net with places;transitions=Array.map snd indices} in
  let reduced=Petri.reduction_net cycle_net in
  let groups=List.map(fun guard->
    Array.to_list(Array.mapi(fun i (_,tr)->
      if guard tr then Some i else None)indices) |>List.filter_map Fun.id)required in
  let order counts =
    let candidates=List.mapi(fun i n->i,n)counts |>List.filter(fun (_,n)->n>0) in
    let steps=Array.of_list(List.map(fun (i,_)->fst indices.(i))candidates) in
    let counts=Array.of_list(List.map snd candidates) in
    let explored=Hashtbl.create 32 and work=ref 0 in
    let rec search marking left =
      check();
      if left=0 then Some [] else if !work>=8192 then None else
      let key=Array.to_list counts in
      if Hashtbl.mem explored key then None else begin
        incr work;Hashtbl.add explored key ();
        let rec choose i=
          if i=Array.length steps then None else
          let event=steps.(i) in
          let tr=net.transitions.(event) in
          if counts.(i)=0 || not(Petri.enabled tr marking) then choose(i+1) else begin
            counts.(i)<-counts.(i)-1;
            let suffix=search (Petri.fire tr marking)(left-1) in
            counts.(i)<-counts.(i)+1;
            match suffix with Some path->Some(event::path) | None->choose(i+1)
          end in
        choose 0
      end in
    search seed (Array.fold_left (+) 0 counts) in
  let rec search blocked limits =
    match limits with
    | []->()
    | limit::rest->
      check();
      match State_equation.balanced_firings ~check ~limit ~groups ~blocked reduced with
      | None->search blocked rest
      | Some counts->
        if not(Option.fold ~none:false ~some:accept (order counts)) then
          search (counts::blocked) rest in
  search [] [10;12;12;14;16;18;22;22;24;26;30;32]

let update net marking sign event =
  List.iter(fun (p,d)->marking.(p)<-(if sign then Z.add else Z.sub)marking.(p) d)
    net.Petri.transitions.(event).delta

let discover ~check ?marking ?(depth_limit=4) ?(allow=fun _->true)
    (net:Petri.t) (structure:Ltl_structure.t) =
  let initial=match marking with Some marking->marking | None->Petri.initial net in
  let events=net.transitions in
  let effects=Hashtbl.create 128 in
  Array.iteri(fun i (tr:Petri.transition)->
    check();
    if allow i && tr.delta<>[] then
      let peers=Option.value ~default:[] (Hashtbl.find_opt effects tr.delta) in
      if List.length peers<8 then Hashtbl.replace effects tr.delta (i::peers))events;
  let inverses=ref [] in
  Array.iteri(fun i (tr:Petri.transition)->
    check();
    if allow i && List.length !inverses<32 && Petri.enabled tr initial then begin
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
  let moves=Array.mapi(fun i (tr:Petri.transition)->
    check();
    if not(allow i) then None else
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
    if allow i then match ev.delta with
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
        if depth<depth_limit then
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
