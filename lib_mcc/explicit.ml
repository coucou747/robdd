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
