type graph = { states:Z.t array array; edges:(string * int) list array; parents:(int * string) option array }
let explore ?(check=(fun()->())) ?bounds ?certified_bounds ?on_bound_exceeded ~bound net =
  let bounds=Option.value ~default:(Array.make(Array.length net.Petri.places)bound)bounds in
  let certified_bounds=Option.value ~default:(Array.make(Array.length net.places)false)certified_bounds in
  let table=Hashtbl.create 128 and queue=Queue.create() and states=Hashtbl.create 128 and edges=Hashtbl.create 128 and parents=Hashtbl.create 128 in
  let add parent marking =
    let violations=Array.to_list(Array.mapi(fun i required->
      if Z.gt required bounds.(i) then Some Bound.{place=i;previous=bounds.(i);required;certified=certified_bounds.(i)} else None)marking)
      |> List.filter_map Fun.id in
    if violations<>[] then begin
      match parent,on_bound_exceeded with
      | Some(_,transition),Some callback->callback Bound.{transition;variables=None;violations}
      | _->Status.fail Bound_exceeded "reachable marking exceeds bound"
    end;
    match Hashtbl.find_opt table marking with Some i->i | None->
      let i=Hashtbl.length table in Hashtbl.add table marking i; Hashtbl.add states i marking;
      Hashtbl.add parents i parent;Queue.add i queue;i in
  ignore(add None (Petri.initial net));
  while not(Queue.is_empty queue) do
    check();let i=Queue.take queue in
    let es=Petri.successors net (Hashtbl.find states i) |> List.map(fun (tr,m)->tr,add (Some(i,tr)) m) in
    Hashtbl.add edges i es
  done;
  let n=Hashtbl.length table in
  {states=Array.init n (Hashtbl.find states);edges=Array.init n (Hashtbl.find edges);parents=Array.init n (Hashtbl.find parents)}
let trace graph index =
  let rec loop i acc=match graph.parents.(i) with None->acc | Some(p,tr)->loop p (tr::acc) in loop index []

(* Every path in this subnet is a path of the original net. The limits
   constrain the search for witnesses, never the verdict. *)
let stable_marking_witnesses ~check net groups =
  let group_count=List.length groups in
  if group_count=0 || group_count>32 then None else
  let membership=Array.make (Array.length net.Petri.places) (-1) in
  let disjoint=List.for_all Fun.id (List.mapi(fun group places->
    List.for_all(fun place->
      check();
      if membership.(place)>=0 then false else begin
        membership.(place)<-group;
        true
      end)places)groups) in
  if not disjoint then None else
  let signatures=Hashtbl.create 16 and candidates=ref [] and selected=ref 0 in
  Array.iter(fun (tr:Petri.transition)->
    check();
    if !selected<64 && List.length tr.pre + List.length tr.post<=64 then begin
      let delta=Array.make group_count Z.zero in
      List.iter(fun (place,weight)->
        let group=membership.(place) in
        if group>=0 then delta.(group)<-Z.add delta.(group) weight)tr.delta;
      let count=Option.value ~default:0 (Hashtbl.find_opt signatures delta) in
      if count<4 then begin
        Hashtbl.replace signatures delta (count+1);
        candidates:=tr::!candidates;
        incr selected
      end
    end) net.transitions;
  let places=List.concat_map Petri.Arcs.touched !candidates |> List.sort_uniq Int.compare |> Array.of_list in
  if Array.length places>256 then None else
  let indexes=Hashtbl.create (Array.length places) in
  Array.iteri(fun i p->Hashtbl.add indexes p i)places;
  let remap=List.map(fun (p,w)->Hashtbl.find indexes p,w) in
  let events=List.rev_map(fun (tr:Petri.transition)->Petri.Arcs.transition tr.id (remap tr.pre) (remap tr.post)) !candidates in
  let initial=Array.map(fun p->net.places.(p).initial)places in
  let totals marking=
    let sums=Array.make group_count Z.zero in
    Array.iteri(fun i p->
      let group=membership.(p) in
      if group>=0 then sums.(group)<-Z.add sums.(group) marking.(i))places;
    sums in
  let initial_totals=totals initial in
  let found=Array.make group_count None and remaining=ref group_count in
  let seen=Hashtbl.create 256 and pending=Queue.create() in
  let enqueue marking path depth =
    if Hashtbl.length seen<256 && not(Hashtbl.mem seen marking) then begin
      Hashtbl.add seen marking ();
      Queue.add (marking,path,depth) pending
    end in
  enqueue initial [] 0;
  while !remaining>0 && not(Queue.is_empty pending) do
    check();
    let marking,path,depth=Queue.take pending in
    Array.iteri(fun group value->
      if found.(group)=None && not(Z.equal value initial_totals.(group)) then begin
        found.(group)<-Some(List.rev path);
        decr remaining
      end)(totals marking);
    if !remaining>0 && depth<6 && Hashtbl.length seen<256 then
      List.iter(fun (event:Petri.transition)->
        if Petri.enabled event marking then
          enqueue (Petri.fire event marking) (event.id::path) (depth+1))events
  done;
  if !remaining=0 then Some(Array.to_list(Array.map Option.get found)) else None
