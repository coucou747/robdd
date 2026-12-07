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

let sample_deadlocks ~check ~samples ~steps net =
  if Array.length net.Petri.transitions>256 || Array.length net.places>256 then Seq.empty else
  let random=Random.State.make [|1270|] in
  let events=Array.to_list net.transitions in
  let rec play remaining marking path =
    check();
    let enabled=List.filter(fun tr->Petri.enabled tr marking)events in
    match enabled with
    | []->Some(path,marking)
    | _ when remaining=0->None
    | _->
      let tr=List.nth enabled (Random.State.int random (List.length enabled)) in
      play (remaining-1) (Petri.fire tr marking) ((tr.id,marking)::path) in
  Seq.init samples (fun _->play steps (Petri.initial net) [])
  |> Seq.filter_map Fun.id

(* Keep an indexed set of enabled firings. Only guards reading a changed
   place need reevaluation after a concrete step. *)
let find_deadlock ~check ~samples ~steps (net:Petri.t) =
  let events=net.transitions and initial=Petri.initial net in
  let readers=Array.make (Array.length initial) [] in
  Array.iteri(fun event (tr:Petri.transition)->
    check();
    List.iter(fun (place,_)->readers.(place)<-event::readers.(place))tr.pre)events;
  let random=Random.State.make [|1270|] in
  let enabled=Array.make (Array.length events) 0 and index=Array.make (Array.length events) (-1) in
  let size=ref 0 in
  let refresh marking event =
    let position=index.(event) in
    if Petri.enabled events.(event) marking then begin
      if position<0 then begin
        index.(event)<- !size;
        enabled.(!size)<-event;
        incr size
      end
    end else if position>=0 then begin
      decr size;
      let moved=enabled.(!size) in
      enabled.(position)<-moved;
      index.(moved)<-position;
      index.(event)<- -1
    end in
  let rec walk marking remaining path =
    check();
    if !size=0 then Some(List.rev path)
    else if remaining=0 then None
    else begin
      let event=enabled.(Random.State.int random !size) in
      let effects=events.(event).delta in
      List.iter(fun (p,delta)->marking.(p)<-Z.add marking.(p) delta)effects;
      List.iter(fun (p,_)->List.iter (refresh marking) readers.(p))effects;
      walk marking (remaining-1) (event::path)
    end in
  Seq.init samples (fun _->
    check();
    let marking=Array.copy initial in
    size:=0;
    Array.fill index 0 (Array.length index) (-1);
    Array.iteri(fun event _->refresh marking event)events;
    walk marking steps [])
  |> Seq.find_map Fun.id
  |> Option.map(fun path->
    let markings,final=List.fold_left(fun (markings,marking) event->
      check();
      let next=Petri.fire events.(event) marking in
      next::markings,next)([initial],initial)path in
    if Array.exists(fun event->Petri.enabled event final)events then
      Status.fail Internal_error "concrete deadlock witness has an enabled transition";
    List.map(fun event->events.(event).id)path,List.rev markings)

type bound_goal = {
  demand : Petri.Arcs.arcs;
  path : int list;
  missing : Z.t;
  depth : int;
  order : int;
}

module Bound_goals = Pqueue.MakeMin(struct
  type t = bound_goal
  let compare a b =
    let score=Z.compare a.missing b.missing in
    if score<>0 then score else
    let depth=Int.compare a.depth b.depth in
    if depth<>0 then depth else Int.compare a.order b.order
end)

(* A predecessor must enable the firing and have enough tokens for the
   successor to cover the demand. Both constraints are componentwise. *)
let bound_predecessor (tr:Petri.transition) demand =
  let shifted=Petri.Arcs.normalize
    (List.rev_append (List.map(fun (place,delta)->place,Z.neg delta)tr.delta) demand) in
  let rec require guard needed = match guard,needed with
    | [],rest -> List.filter(fun (_,tokens)->Z.sign tokens>0)rest
    | rest,[] -> rest
    | (p,w)::gs,(q,n)::ns when p=q -> (p,Z.max w n)::require gs ns
    | (p,w)::gs,(q,_)::_ when p<q -> (p,w)::require gs needed
    | _,(q,n)::ns ->
      if Z.sign n>0 then (q,n)::require guard ns else require guard ns in
  require tr.pre shifted

let focused_bound_witness ~check ~deadline (net:Petri.t) ~producers ~initial
    ~certified ~bounds place bound =
  let goals=Bound_goals.create () and seen=Hashtbl.create 128 in
  let scanned=ref 0 and stored_terms=ref 0 in
  let event_stamp=Array.make (Array.length net.transitions) 0 in
  let exception Exhausted in
  let exception Witness of int list in
  let check_search () =
    check();
    if Unix.gettimeofday()>=deadline then raise Exhausted in
  let push demand path depth =
    if List.exists(fun (place,tokens)->certified.(place) && Z.gt tokens bounds.(place))demand
       || Hashtbl.mem seen demand then ()
    else begin
      let missing=List.fold_left(fun total (place,tokens)->
        Z.add total (Z.max Z.zero (Z.sub tokens initial.(place))))Z.zero demand in
      if Z.equal missing Z.zero then raise(Witness path);
      let order=Hashtbl.length seen in
      stored_terms:= !stored_terms+List.length demand;
      if order>=16384 || !stored_terms>262144 then raise Exhausted;
      Hashtbl.add seen demand ();
      Bound_goals.add goals {demand;path;missing;depth;order}
    end in
  let rec search () =
    check_search();
    match Bound_goals.pop_min goals with
    | None -> None
    | Some goal ->
      (* Only consider firings that can supply a token currently demanded.
         The index is reused across queries and avoids scanning the net
         at every search node. *)
      List.iter(fun (place,_)->List.iter(fun event->
        check_search();
        if event_stamp.(event)<>goal.order+1 then begin
          event_stamp.(event)<-goal.order+1;
          incr scanned;
          if !scanned>262144 then raise Exhausted;
          let demand=bound_predecessor net.transitions.(event) goal.demand in
          push demand (event::goal.path) (goal.depth+1)
        end)producers.(place))goal.demand;
      search () in
  try push [place,bound] [] 0;search () with
  | Exhausted -> None
  | Witness path -> Some path

let upper_bound_witnesses ?(timeout=Config.defaults.timeout) ?(on_certified=ignore)
    ~check ~on_result net reduction queries =
  let certified=Reduction.certified reduction and bounds=Reduction.bounds reduction in
  let queries=List.map(fun (id,places)->
    check();id,List.map(Petri.place_index net)places)queries in
  let budget=Planner_budget.create ~timeout in
  let deadline=budget.started+.Planner_budget.limit budget in
  let targets=List.filter_map(function
    | _,[place] when not certified.(place) -> Some place
    | _ -> None)queries in
  let additional=Reduction.targeted_place_bounds ~check
    ~deadline:(budget.started+.budget.seconds/.2.) net targets in
  let certified,bounds=match additional with
    | []->certified,bounds
    | _->
      let certified=Array.copy certified and bounds=Array.copy bounds in
      List.iter(fun (place,bound)->certified.(place)<-true;bounds.(place)<-bound)additional;
      certified,bounds in
  let total values places=List.fold_left(fun n place->Z.add n values.(place))Z.zero places in
  let pending=List.filter_map(fun (id,places)->
    if List.for_all(fun place->certified.(place))places
    then Some(id,places,total bounds places) else None)queries |> ref in
  on_certified (List.map(fun (id,_,bound)->id,bound) !pending);
  let proved=ref [] in
  let observe marking path=
    pending:=List.filter(fun (id,places,bound)->
      if Z.equal (total marking places) bound then begin
        on_result id bound;
        proved:=(id,(bound,List.rev path))::!proved;
        false
      end else true) !pending in
  let initial=Petri.initial net in
  observe initial [];
  if Array.length net.Petri.places<=256 && Array.length net.transitions<=64 then begin
    let seen=Hashtbl.create 256 and queue=Queue.create() in
    let enqueue marking path depth=
      if Hashtbl.length seen<256 && not(Hashtbl.mem seen marking) then begin
        Hashtbl.add seen marking ();
        observe marking path;
        Queue.add (marking,path,depth) queue
      end in
    Hashtbl.add seen initial ();
    Queue.add (initial,[],0) queue;
    while !pending<>[] && not(Queue.is_empty queue) && Hashtbl.length seen<256 do
      let marking,path,depth=Queue.take queue in
      if depth<4 then Array.iter(fun (tr:Petri.transition)->
        check();
        if !pending<>[] && Hashtbl.length seen<256 && Petri.enabled tr marking then begin
          let repetitions=Option.value ~default:Z.one (Petri.max_enabled_repetitions tr marking) in
          let fire count=
            let next=Array.copy marking in
            List.iter(fun (place,delta)->next.(place)<-Z.add next.(place) (Z.mul count delta))tr.delta;
            enqueue next ((tr.id,count)::path) (depth+1) in
          fire repetitions;
          if Z.gt repetitions Z.one then fire Z.one
        end) net.transitions
    done
  end;
  let singles=List.filter_map(function id,[place],bound->Some(id,place,bound) | _->None) !pending in
  if singles<>[] then begin
    let producers=Array.make (Array.length initial) [] in
    let disabled=Reduction.disabled_transitions reduction in
    (try
       for i=Array.length net.transitions-1 downto 0 do
         check();Planner_budget.check budget;
         if not disabled.(i) then
           List.iter(fun (place,delta)->
             if Z.sign delta>0 then producers.(place)<-i::producers.(place))net.transitions.(i).delta
       done;
       let rec visit remaining = function
         | [] -> ()
         | (id,place,bound)::rest ->
           check();
           let now=Unix.gettimeofday() in
           if now<deadline then begin
             if not(List.mem_assoc id !proved) then begin
               let share=now+.(deadline-.now)/.float_of_int remaining in
               Option.iter(fun path->
                 let marking=Array.copy initial in
                 let firings=List.fold_left(fun firings event->
                   check();
                   let tr=net.transitions.(event) in
                   if not(Petri.enabled tr marking) then
                     Status.fail Internal_error "upper-bound witness contains a disabled firing";
                   List.iter(fun (p,delta)->marking.(p)<-Z.add marking.(p) delta)tr.delta;
                   (tr.id,Z.one)::firings)[]path in
                 if not(Z.equal marking.(place) bound) then
                   Status.fail Internal_error "upper-bound witness does not attain the certified bound";
                 observe marking firings)
                 (focused_bound_witness ~check ~deadline:share net ~producers
                    ~initial ~certified ~bounds place bound)
             end;
             visit (remaining-1) rest
           end in
       visit (List.length singles) singles
     with Planner_budget.Exhausted -> ())
  end;
  !proved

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
