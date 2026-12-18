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
let find_deadlock ?(workers=1) ~check ~samples ~steps (net:Petri.t) =
  let events=net.transitions and initial=Petri.initial net in
  let readers=Array.make (Array.length initial) [] in
  Array.iteri(fun event (tr:Petri.transition)->
    check();
    List.iter(fun (place,_)->readers.(place)<-event::readers.(place))tr.pre)events;
  let lanes=Mcc_domains.count ~workers ~jobs:samples in
  let found=Atomic.make false in
  let play lane =
    let random=Random.State.make (if lane=0 then [|1270|] else [|1270;lane|]) in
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
      if Atomic.get found then None else begin
        check();
        if !size=0 then Some(List.rev path)
        else if remaining=0 then None
        else begin
          let event=enabled.(Random.State.int random !size) in
          let effects=events.(event).delta in
          List.iter(fun (p,delta)->marking.(p)<-Z.add marking.(p) delta)effects;
          List.iter(fun (p,_)->List.iter (refresh marking) readers.(p))effects;
          walk marking (remaining-1) (event::path)
        end
      end in
    let samples=samples/lanes+Bool.to_int(lane<samples mod lanes) in
    let rec sample remaining =
      if remaining=0 || Atomic.get found then None else begin
        check();
        let marking=Array.copy initial in
        size:=0;
        Array.fill index 0 (Array.length index) (-1);
        Array.iteri(fun event _->refresh marking event)events;
        match walk marking steps [] with
        | Some _ as path->Atomic.set found true;path
        | None->sample (remaining-1)
      end in
    sample samples
  in
  Mcc_domains.init ~workers:lanes lanes play
  |> Array.find_map Fun.id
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

type coverability = Covered of int list | Uncoverable | Incomplete

(* Demands are sorted, sparse markings. If the smaller demand is already
   covered by the backwards closure, so is every marking above it. *)
let rec demand_leq left right = match left,right with
  | [],_ -> true
  | _,[] -> false
  | (p,n)::ps,(q,m)::qs when p=q -> Z.leq n m && demand_leq ps qs
  | (p,_)::_,(q,_)::qs -> p>q && demand_leq left qs

let bound_coverability ~check ~deadline ~predecessors ~excluded ~remember_excluded ~impossible
    initial demand =
  let goals=Bound_goals.create () and anchors=Hashtbl.create 128 in
  let size=ref 0 and stored_terms=ref 0 and work=ref 0 in
  let exception Exhausted in
  let exception Witness of int list in
  let check_search () =
    check();
    if Unix.gettimeofday()>=deadline then raise Exhausted in
  let spend () =
    incr work;
    if !work>8_000_000 then raise Exhausted;
    if !work land 1023=0 then check_search () in
  let anchored place=Option.value ~default:[] (Hashtbl.find_opt anchors place) in
  let rec subsuming_goal ~after demand = function
    | goal::rest when goal.order>after ->
      spend();
      demand_leq goal.demand demand || subsuming_goal ~after demand rest
    | _ -> false in
  let subsumed ~after demand =
    List.exists(fun (place,_)->
      subsuming_goal ~after demand (anchored place))demand in
  let push demand path depth =
    spend();
    if not(Hashtbl.mem excluded demand || impossible demand || subsumed ~after:(-1) demand) then begin
      let missing=List.fold_left(fun total (place,tokens)->
        Z.add total (Z.max Z.zero (Z.sub tokens initial.(place))))Z.zero demand in
      if Z.equal missing Z.zero then raise(Witness path);
      let anchor=fst(List.hd demand) in
      let goal={demand;path;missing;depth;order= !size} in
      stored_terms:= !stored_terms+List.length demand;
      if !size>=131_072 || !stored_terms>2_097_152 then raise Exhausted;
      incr size;
      Hashtbl.replace anchors anchor (goal::anchored anchor);
      Bound_goals.add goals goal
    end in
  let rec search () =
    check_search();
    match Bound_goals.pop_min goals with
    | None ->
      (* Only a completed closure can supply reusable negative answers. *)
      Hashtbl.iter(fun _->List.iter(fun goal->remember_excluded goal.demand))anchors;
      Uncoverable
    | Some goal ->
      if not(subsumed ~after:goal.order goal.demand) then
        List.iter(fun (event,demand)->push demand (event::goal.path) (goal.depth+1))
          (predecessors ~spend goal.demand);
      search () in
  try check_search ();push demand [] 0;search () with
  | Exhausted -> Incomplete
  | Witness path -> Covered path

let create_coverability_search ~check ~budget (net:Petri.t) ~disabled ~initial ~certified ~bounds sums =
  let producers=Array.make (Array.length initial) [] in
  for i=Array.length net.transitions-1 downto 0 do
    check();Planner_budget.check budget;
    if not disabled.(i) then
      List.iter(fun (place,delta)->
        if Z.sign delta>0 then producers.(place)<-i::producers.(place))net.transitions.(i).delta
  done;
  let sums=Array.of_list sums in
  let membership=Array.make (Array.length initial) [] in
  Array.iteri(fun i (places,_)->
    check();Planner_budget.check budget;
    Array.iter(fun place->membership.(place)<-i::membership.(place))places)sums;
  let impossible demand =
    List.exists(fun (p,n)->certified.(p) && Z.gt n bounds.(p))demand ||
    let totals=Hashtbl.create 8 in
    List.exists(fun (p,n)->List.exists(fun group->
      let total=Z.add n (Option.value ~default:Z.zero (Hashtbl.find_opt totals group)) in
      Hashtbl.replace totals group total;
      Z.gt total (snd sums.(group)))membership.(p))demand in
  fun ~cache_terms ->
  let cache=Hashtbl.create 256 and excluded=Hashtbl.create 256 in
  let cached_terms=ref 0 and excluded_terms=ref 0 in
  let remember_excluded demand =
    let terms=1+List.length demand in
    if !excluded_terms+terms<=cache_terms && not(Hashtbl.mem excluded demand) then begin
      excluded_terms:= !excluded_terms+terms;
      Hashtbl.add excluded demand ()
    end in
  let event_stamp=Array.make (Array.length net.transitions) 0 in
  let stamp=ref 0 in
  let predecessors ~spend demand = match Hashtbl.find_opt cache demand with
    | Some previous -> previous
    | None ->
      incr stamp;
      (* A firing with no positive effect on the demand has a
         predecessor at least as large as the demand itself. *)
      let previous=List.concat_map(fun (place,_)->
        List.filter_map(fun event->
          spend();
          if event_stamp.(event)= !stamp then None else begin
            event_stamp.(event)<- !stamp;
            let before=bound_predecessor net.transitions.(event) demand in
            if impossible before then None else Some(event,before)
          end)producers.(place))demand in
      let terms=List.fold_left(fun count (_,before)->count+1+List.length before)
        (1+List.length demand)previous in
      if !cached_terms+terms<=cache_terms then begin
        cached_terms:= !cached_terms+terms;
        Hashtbl.add cache demand previous
      end;
      previous in
  fun ~deadline demand ->
    bound_coverability ~check ~deadline ~predecessors ~excluded ~remember_excluded ~impossible initial demand

let replay_coverability ~check (net:Petri.t) initial demand path =
  let marking=Array.copy initial in
  List.iter(fun event->
    check();
    let tr=net.transitions.(event) in
    if not(Petri.enabled tr marking) then
      Status.fail Internal_error "coverability witness contains a disabled firing";
    List.iter(fun (p,delta)->marking.(p)<-Z.add marking.(p) delta)tr.delta)path;
  if List.exists(fun (p,n)->Z.lt marking.(p) n)demand then
    Status.fail Internal_error "coverability witness does not cover its demand";
  marking

(* One cache bundle per lane. Domains exchange only finished results, then the
   caller consumes them in input order. A later wave can reuse the lane cache. *)
let search_coverability_targets ~workers ~batch ~check ~budget initialize targets solve consume =
  let targets=Array.of_list targets in
  let size=Array.length targets in
  if size>0 then begin
    let lanes=Mcc_domains.count ~workers ~jobs:size in
    let batch=if lanes=1 then 1 else batch in
    let searches=Array.init lanes (fun _->initialize ~cache_terms:(1_048_576/lanes)) in
    let deadline=budget.Planner_budget.started+.Planner_budget.limit budget in
    let rec visit first =
      check();
      let now=Unix.gettimeofday() in
      if first<size && now<deadline then begin
        let pending=size-first in
        let jobs=min pending (lanes*batch) in
        let count=min lanes jobs in
        let share=min deadline (now+.(deadline-.now)*.float_of_int jobs/.float_of_int pending) in
        let results=Mcc_domains.init ~workers:count count (fun lane->
          let rec collect offset acc =
            if offset>=jobs then List.rev acc else
            let target=targets.(first+offset) in
            let now=Unix.gettimeofday() in
            let lane_pending=1+(jobs-1-offset)/count in
            let target_deadline=now+.(share-.now)/.float_of_int lane_pending in
            let result=solve searches.(lane) target_deadline target in
            collect (offset+count) ((offset,target,result)::acc) in
          collect lane []) in
        let ordered=Array.to_list results |> List.concat |>
          List.sort(fun (a,_,_) (b,_,_)->Int.compare a b) in
        if List.for_all(fun (_,target,result)->consume target result)ordered then visit (first+jobs)
      end in
    visit 0
  end

(* Only decisive answers leave the probe. A positive firing path is always
   replayed on the source net before it can establish a verdict. *)
let short_quasi_liveness ~check ~timeout (net:Petri.t) =
  let exception Probe_expired in
  let deadline=Unix.gettimeofday()+.timeout in
  let check_probe () =
    check();
    if Unix.gettimeofday()>=deadline then raise Probe_expired in
  let initial=Petri.initial net in
  let producers=Array.make (Array.length initial) [] in
  let missing demand=List.find_opt(fun (place,count)->Z.lt initial.(place) count)demand in
  let rec prefix depth demand =
    check_probe();
    match missing demand with
    | None -> true
    | Some _ when depth=0 -> false
    | Some(place,_) ->
      List.exists(fun i->prefix (depth-1) (bound_predecessor net.transitions.(i) demand))
        producers.(place) in
  try
    for i=Array.length net.transitions-1 downto 0 do
      check_probe();
      List.iter(fun (place,delta)->
        if Z.sign delta>0 then producers.(place)<-i::producers.(place))net.transitions.(i).delta
    done;
    Array.for_all(fun (tr:Petri.transition)->prefix 2 tr.pre)net.transitions
  with Probe_expired -> false

let growing_cycle ~check ~deadline (net:Petri.t) ~event ~places =
  let exception Exhausted in
  let check ()=check();if Unix.gettimeofday()>=deadline then raise Exhausted in
  let initial=Petri.initial net in
  let producers=Array.make (Array.length initial) [] in
  let extension=Petri.transition net event in
  let dominates before after=
    Array.for_all2 Z.leq before after &&
    List.exists(fun p->Z.gt after.(p) before.(p))places in
  let replay events =
    let rec run marking prefix history = function
      | []->
        List.find_map(fun (before,length)->
          if dominates before marking then begin
            let path=List.rev prefix in
            Some(List.take length path,List.drop length path)
          end else None)history
      | (tr:Petri.transition)::tail->
        if not(Petri.enabled tr marking) then None else
        let next=Petri.fire tr marking in
        run next (tr.id::prefix) ((marking,List.length prefix)::history) tail in
    run initial [] [] events in
  let rec search depth demand suffix =
    check();
    match List.find_opt(fun (p,n)->Z.lt initial.(p) n)demand with
    | None->replay suffix
    | Some _ when depth=0->None
    | Some(p,_)->List.find_map(fun (tr:Petri.transition)->
        search (depth-1) (bound_predecessor tr demand) (tr::suffix))producers.(p) in
  try
    for i=Array.length net.transitions-1 downto 0 do
      check();
      let tr=net.transitions.(i) in
      List.iter(fun (p,d)->if Z.sign d>0 then producers.(p)<-tr::producers.(p))tr.delta
    done;
    List.find_map(fun depth->search depth extension.pre [extension])[0;1;2;3;4]
  with Exhausted->None

let direct_safety_or_quasi ?(workers=1) ~timeout ~check (net:Petri.t) reduction ~one_safe =
  check();
  let budget=Planner_budget.create ~timeout in
  let initial=Petri.initial net in
  let certified=Reduction.certified reduction and bounds=Reduction.bounds reduction
  and disabled=Reduction.disabled_transitions reduction in
  if not one_safe && Array.exists Fun.id disabled then begin
    let i=Option.get (Array.find_index Fun.id disabled) in
    Some(false,Some(net.transitions.(i).id,[]))
  end else
  let demands=if one_safe then
      Array.to_list(Array.mapi(fun p (place:Petri.place)->
        check();
        if certified.(p) && Z.leq bounds.(p) Z.one then None
        else Some(place.id,[p,Z.of_int 2]))net.places) |> List.filter_map Fun.id
    else Array.to_list net.transitions |> List.filter_map(fun (tr:Petri.transition)->
      check();
      if Petri.enabled tr initial then None else Some(tr.id,tr.pre)) in
  let remaining=ref(List.length demands) and answer=ref None in
  try
    if demands<>[] then begin
      let initialize=create_coverability_search ~check ~budget net ~disabled ~initial ~certified ~bounds
        (Reduction.reachable_sums reduction) in
      let consume (id,demand) result =
        (match result with
         | Uncoverable when not one_safe->answer:=Some(false,Some(id,[]))
         | Covered path->
           ignore(replay_coverability ~check net initial demand path);
           if one_safe then
             answer:=Some(false,Some(id,List.map(fun i->net.transitions.(i).id)path))
           else decr remaining
         | Uncoverable->decr remaining
         | Incomplete->());
        Option.is_none !answer in
      search_coverability_targets ~workers ~batch:8 ~check ~budget initialize demands
        (fun cover deadline (_,demand)->cover ~deadline demand) consume
    end;
    match !answer with Some _ as result->result | None when !remaining=0->Some(true,None) | None->None
  with Planner_budget.Exhausted -> None

let schedule_firings ?(on_stop=fun _ _->false) ~check ~deadline net initial counts ~observe =
  let indices=Array.to_list(Array.mapi(fun i count->i,count)counts)
    |>List.filter_map(fun (i,n)->if Z.sign n>0 then Some i else None)
    |>Array.of_list in
  let random=Random.State.make [|137;507|] in
  let exception Finished in
  let check ()=check();if Unix.gettimeofday()>=deadline then raise Finished in
  try
    for sample=0 to 63 do
      check();
      if sample>0 then
        for i=Array.length indices-1 downto 1 do
          let j=Random.State.int random (i+1) in
          let index=indices.(i) in indices.(i)<-indices.(j);indices.(j)<-index
        done;
      let marking=Array.copy initial and remaining=Array.copy counts in
      let rec replay steps path =
        check();
        if steps>0 then
          match Array.find_map(fun i->
            let tr=net.Petri.transitions.(i) in
            if Z.sign remaining.(i)<=0 || not(Petri.enabled tr marking) then None else
            let count=Option.fold ~none:remaining.(i) ~some:(Z.min remaining.(i))
              (Petri.max_enabled_repetitions tr marking) in
            Some(i,tr,if sample mod 3=2 then Z.one else count))indices with
          | None->if on_stop marking path then raise Finished
          | Some(i,tr,count)->
            remaining.(i)<-Z.sub remaining.(i) count;
            List.iter(fun (p,delta)->marking.(p)<-Z.add marking.(p) (Z.mul count delta))tr.delta;
            let path=(tr.id,count)::path in
            if observe marking path then raise Finished;
            replay (steps-1) path
        else if on_stop marking path then raise Finished in
      replay 4096 []
    done
  with Finished->()

(* The maxima of an incomplete exploration are only lower bounds. Publish
   them as exact StateSpace metrics once a constructive firing witness
   reaches a certified structural upper bound. *)
let state_space_witnesses ~check ~timeout ~on_result (net:Petri.t) reduction =
  let initial=Petri.initial net in
  let initial_total=Array.fold_left Z.add Z.zero initial in
  let initial_max=Array.fold_left Z.max Z.zero initial in
  let bounds=Reduction.bounds reduction and certified=Reduction.invariant_bounds reduction in
  let sums=Reduction.marking_sums reduction in
  let limits=Array.mapi(fun p b->if certified.(p) then Some b else None)bounds in
  let nonincreasing=Array.make (Array.length initial) true
  and monotone=Array.make (Array.length initial) true
  and producers=Array.make (Array.length initial) [] in
  let enabled_initial=ref [] in
  Array.iteri(fun i (tr:Petri.transition)->
    check();
    if Petri.enabled tr initial then enabled_initial:=tr::!enabled_initial;
    List.iter(fun(p,d)->
      if Z.sign d>0 then begin nonincreasing.(p)<-false;producers.(p)<-i::producers.(p) end
      else monotone.(p)<-false)tr.delta)net.transitions;
  (* If all initially enabled firings consume a nonincreasing place, its
     initial value is impossible after the first step. This helps bound
     the total in nets with a one-shot initialization phase. *)
  let later=Array.copy limits in
  (match !enabled_initial with
   | []->()
   | first::rest->
     List.iter(fun(p,d)->
       if Z.sign d<0 && nonincreasing.(p) then begin
         let largest=List.fold_left(fun change tr->Z.max change (Petri.delta tr p))d rest in
         if Z.sign largest<0 then later.(p)<-Some(Z.add initial.(p) largest)
       end)first.delta);
  let max_cap=if !enabled_initial=[] then Some initial_max else if Array.for_all Option.is_some limits then
    Some(Array.fold_left Z.max Z.zero bounds) else None in
  let total_cap=if !enabled_initial=[] then Some initial_total else
    Option.map(Z.max initial_total)(Marking_facts.total_upper ~check ~bounds:later sums) in
  let place_answer=ref None and total_answer=ref None in
  let observe marking path=
    let maximum=Array.fold_left Z.max Z.zero marking and total=Array.fold_left Z.add Z.zero marking in
    let record answer cap key value=
      if !answer=None && cap=Some value then begin
        answer:=Some value;
        on_result key value (List.rev path)
      end in
    record place_answer max_cap "max_token_in_place" maximum;
    record total_answer total_cap "max_token_per_marking" total in
  observe initial [];
  let deadline=Unix.gettimeofday()+.timeout in
  let exception Expired in
  let check_probe ()=check();if Unix.gettimeofday()>=deadline then raise Expired in
  let complete ()=
    (max_cap=None || !place_answer<>None) && (total_cap=None || !total_answer<>None) in
  let attempt target cap =
    (* Rank firings by distance to a positive producer of the target.
       Relaxed distances only guide the search; every selected event is
       enabled in the concrete marking and its exact effect is applied. *)
    let place_distance=Array.make (Array.length initial) (-1) in
    let event_distance=Array.make (Array.length net.transitions) (-1) in
    let queue=Queue.create () in
    place_distance.(target)<-0;Queue.add target queue;
    while not(Queue.is_empty queue) do
      check_probe();
      let p=Queue.take queue in
      let distance=place_distance.(p)+1 in
      List.iter(fun event->
        if event_distance.(event)<0 then begin
          event_distance.(event)<-distance;
          List.iter(fun (source,_)->
            if place_distance.(source)<0 then begin
              place_distance.(source)<-distance;
              Queue.add source queue
            end)net.transitions.(event).pre
        end)producers.(p)
    done;
    let order=Array.to_list(Array.mapi(fun i d->if d<0 then None else Some i)event_distance)
      |>List.filter_map Fun.id
      |>List.sort(fun a b->
        let cmp=Int.compare event_distance.(a) event_distance.(b) in
        if cmp=0 then Int.compare a b else cmp) |>Array.of_list in
    let marking=Array.copy initial in
    let rec advance remaining stagnant best path =
      check_probe();
      if not(complete ()) && Z.lt marking.(target) cap && remaining>0 && stagnant<512 then
        match Array.find_opt(fun event->
          Petri.enabled net.transitions.(event) marking)order with
        | None->()
        | Some event->
          List.iter(fun(p,d)->marking.(p)<-Z.add marking.(p) d)net.transitions.(event).delta;
          let path=event::path in
          observe marking path;
          let value=marking.(target) in
          let improved=Z.gt value best in
          advance (remaining-1) (if improved then 0 else stagnant+1) (Z.max value best) path in
    advance (max 4096 (8*Array.length initial)) 0 initial.(target) [] in
  (try
     if not(complete ()) && timeout>0. then
       Option.iter(fun cap->
         let targets=Array.to_list(Array.mapi(fun p b->
           if certified.(p) && Z.equal b cap && Z.lt initial.(p) cap then Some p else None)bounds)
           |>List.filter_map Fun.id
           |>List.stable_sort(fun p q->Bool.compare monotone.(q) monotone.(p)) in
         List.iter(fun p->if not(complete ()) then attempt p cap)targets)max_cap
   with Expired->());
  !place_answer,!total_answer

let upper_bound_witnesses ?(workers=1) ?(timeout=Config.defaults.timeout) ?(on_certified=ignore)
    ?(state_equation=false)
    ?(on_excluded=(fun _ _->())) ~check ~on_result net reduction queries =
  let certified=Reduction.certified reduction and bounds=Reduction.bounds reduction in
  let lookup=Property.place_lookup net in
  let queries=List.map(fun (id,places)->
    check();id,List.map lookup places)queries in
  let initial=Petri.initial net in
  let total values places=List.fold_left(fun n place->Z.add n values.(place))Z.zero places in
  let proved=ref [] in
  let publish id bound path =
    on_result id bound;
    proved:=(id,(bound,path))::!proved in
  let queries=List.filter(fun (id,places)->
    let weights=Hashtbl.create (List.length places) in
    List.iter(fun place->
      Hashtbl.replace weights place (1+Option.value ~default:0 (Hashtbl.find_opt weights place)))places;
    let nonincreasing=Array.for_all(fun (tr:Petri.transition)->
      check();
      Z.sign(List.fold_left(fun n (place,delta)->
        match Hashtbl.find_opt weights place with
        | None->n
        | Some weight->Z.add n (Z.mul (Z.of_int weight) delta))Z.zero tr.delta)<=0)net.transitions in
    if nonincreasing then publish id (total initial places) [];
    not nonincreasing)queries in
  let budget=Planner_budget.create ~timeout in
  let deadline=budget.started+.Planner_budget.limit budget in
  let targets=List.concat_map(fun (_,places)->
    List.filter(fun place->not certified.(place))places)queries |> List.sort_uniq Int.compare in
  let sums=ref (Reduction.reachable_sums reduction) in
  let additional=Reduction.targeted_place_bounds ~workers ~check
    ~on_group:(fun places bound->sums:=(places,bound)::!sums)
    ~deadline:(budget.started+.budget.seconds/.2.) net targets in
  let certified,bounds=match additional with
    | []->certified,bounds
    | _->
      let certified=Array.copy certified and bounds=Array.copy bounds in
      List.iter(fun (place,bound)->certified.(place)<-true;bounds.(place)<-bound)additional;
      certified,bounds in
  let certified_total places =
    if List.for_all(fun place->certified.(place))places then Some(total bounds places) else None in
  let groups=Array.of_list !sums in
  let membership=Array.make (Array.length bounds) [] in
  Array.iteri(fun index (places,_)->
    check();
    Array.iter(fun place->membership.(place)<-index::membership.(place))places)groups;
  let structural=List.filter_map(fun (id,places)->
    check();
    let counts=Hashtbl.create (List.length places) in
    List.iter(fun place->
      let count=Option.value ~default:0 (Hashtbl.find_opt counts place) in
      Hashtbl.replace counts place (count+1))places;
    let group_usage=Hashtbl.create 8 in
    let known=ref Z.zero and unknown=ref 0 in
    Hashtbl.iter(fun place count->
      check();
      let contribution=if certified.(place) then Z.mul (Z.of_int count) bounds.(place) else Z.zero in
      let missing=if certified.(place) then 0 else 1 in
      known:=Z.add !known contribution;
      unknown:= !unknown+missing;
      List.iter(fun index->
        let weight,covered,covered_unknown=Option.value ~default:(0,Z.zero,0)
          (Hashtbl.find_opt group_usage index) in
        Hashtbl.replace group_usage index
          (max weight count,Z.add covered contribution,covered_unknown+missing)
      )membership.(place))counts;
    (* One weighted group cap can replace the individual caps of its members. *)
    let bound=Hashtbl.fold(fun index (weight,covered,covered_unknown) best->
      if covered_unknown<> !unknown then best else
      let _,capacity=groups.(index) in
      let limit=Z.add (Z.sub !known covered) (Z.mul (Z.of_int weight) capacity) in
      Some(match best with None->limit | Some bound->Z.min bound limit)
    )group_usage (if !unknown=0 then Some !known else None) in
    Option.map(fun bound->id,bound)bound)queries in
  let candidates=if state_equation then begin
    let until=min deadline (Unix.gettimeofday()+.3.) in
    let equation=Petri.reduction_net net in
    List.filter_map(fun (id,places)->
      Option.map(fun (cap,firings)->id,cap,firings)
        (State_equation.maximize_marking ~check ~deadline:until equation places))queries
  end else [] in
  let candidate_index=Hashtbl.create (List.length candidates) in
  List.iter(fun (id,cap,_)->Hashtbl.add candidate_index id cap)candidates;
  let pending=List.filter_map(fun (id,places)->
    let bound=match List.assoc_opt id structural,Hashtbl.find_opt candidate_index id with
      | Some a,Some b->Some(Z.min a b)
      | Some _ as bound,None | None,(Some _ as bound)->bound
      | None,None->None in
    Option.map(fun bound->id,places,bound)bound)queries |> ref in
  on_certified (List.map(fun (id,_,bound)->id,bound) !pending);
  let observe marking path=
    pending:=List.filter(fun (id,places,bound)->
      if Z.equal (total marking places) bound then begin
        publish id bound (List.rev path);
        false
      end else true) !pending in
  observe initial [];
  List.iter(fun (_,_,counts)->
    if !pending<>[] then
      schedule_firings ~check ~deadline:(min deadline (Unix.gettimeofday()+.0.2))
        net initial counts ~observe:(fun marking path->observe marking path;!pending=[]))candidates;
  if !pending<>[] && budget.seconds>0. then begin
    let prefix_deadline=min deadline (Unix.gettimeofday()+.min 1. (budget.seconds/.4.)) in
    let limit=max 1 (min 256 (262_144 / max 1 (Array.length initial))) in
    let exception Prefix_finished in
    let seen=Hashtbl.create 256 and queue=Queue.create() in
    let visit marking path depth=
      if not(Hashtbl.mem seen marking) then begin
        observe marking path;
        if Hashtbl.length seen<limit then begin
          let marking=Array.copy marking in
          Hashtbl.add seen marking ();
          Queue.add (marking,path,depth) queue
        end
      end in
    Hashtbl.add seen initial ();
    Queue.add (initial,[],0) queue;
    (try while !pending<>[] && not(Queue.is_empty queue) do
      let marking,path,depth=Queue.take queue in
      if depth<4 && (depth=0 || Hashtbl.length seen<limit) then begin
        let next=Array.copy marking in
        Array.iter(fun (tr:Petri.transition)->
          if !pending=[] || Unix.gettimeofday()>=prefix_deadline then raise Prefix_finished;
          check();
          if tr.delta<>[] && Petri.enabled tr marking then begin
            let repetitions=Option.value ~default:Z.one (Petri.max_enabled_repetitions tr marking) in
            let fire count=
              List.iter(fun (place,delta)->next.(place)<-Z.add marking.(place) (Z.mul count delta))tr.delta;
              visit next ((tr.id,count)::path) (depth+1) in
            fire repetitions;
            if !pending<>[] && Z.gt repetitions Z.one then fire Z.one;
            List.iter(fun (place,_)->next.(place)<-marking.(place))tr.delta
          end) net.transitions
      end
    done with Prefix_finished->())
  end;
  let singles=List.filter_map(function
    | id,[place] when not(List.mem_assoc id !proved) -> Some(id,place)
    | _ -> None)queries in
  let joint=List.filter_map(fun (id,places,bound)->
    match places,certified_total places with
    | _::_::_,Some individual when Z.equal individual bound->
      let demand=List.sort_uniq Int.compare places |> List.filter_map(fun place->
        if Z.sign bounds.(place)>0 then Some(place,bounds.(place)) else None) in
      Some(id,demand)
    | _->None) !pending in
  let targets=List.map(fun (id,place)->id,`Single place)singles
    @ List.map(fun (id,demand)->id,`Joint demand)joint in
  if targets<>[] && Unix.gettimeofday()<deadline then begin
    (try
       let initialize=create_coverability_search ~check ~budget net
         ~disabled:(Reduction.disabled_transitions reduction) ~initial ~certified ~bounds !sums in
       let resolve_single cover_demand share place =
         let thresholds=ref [] and witnesses=ref [] in
         let cover threshold =
           match cover_demand ~deadline:share [place,threshold] with
           | Uncoverable->thresholds:=threshold::!thresholds;Uncoverable
           | result->result in
         let record threshold path =
           let value=List.fold_left(fun n event->
             check();Z.add n (Petri.delta net.transitions.(event) place))initial.(place)path in
           witnesses:=(threshold,path)::!witnesses;
           value,path in
         let rec narrow ((lower,_) as best) upper =
           if Z.equal lower upper then Some best else
           let threshold=Z.div (Z.add (Z.add lower upper) Z.one) (Z.of_int 2) in
           match cover threshold with
           | Covered path -> narrow (record threshold path) upper
           | Uncoverable -> narrow best (Z.pred threshold)
           | Incomplete -> None in
         let initial_best=initial.(place),[] in
         let threshold=if certified.(place) then bounds.(place) else Z.succ initial.(place) in
         let result=match cover threshold with
           | Covered path ->
             let (value,_) as best=record threshold path in
             if certified.(place) then Some best else
             (match cover (Z.succ value) with Uncoverable->Some best | _->None)
           | Uncoverable -> narrow initial_best (Z.pred threshold)
           | Incomplete -> None in
         List.rev !thresholds,List.rev !witnesses,result in
       let firings path=List.map(fun event->net.transitions.(event).id,Z.one)path in
       let resolve cover_demand share (_,target) =
         match target with
         | `Single place->`Single(place,resolve_single cover_demand share place)
         | `Joint demand->`Joint(demand,cover_demand ~deadline:share demand) in
       let observe_path demand path =
         let marking=replay_coverability ~check net initial demand path in
         observe marking (List.rev(firings path)) in
       let consume (id,_) outcome =
         (match outcome with
          | `Single(place,(thresholds,witnesses,result))->
            List.iter(on_excluded id)thresholds;
            List.iter(fun (threshold,path)->observe_path [place,threshold] path)witnesses;
            Option.iter(fun (value,path)->
              if not(List.mem_assoc id !proved) then publish id value (firings path);
              pending:=List.filter(fun (other,_,_)->other<>id) !pending)result
          | `Joint(demand,Covered path)->observe_path demand path
          | `Joint(_,(Uncoverable|Incomplete))->());
         true in
       search_coverability_targets ~workers ~batch:1 ~check ~budget initialize targets resolve consume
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
