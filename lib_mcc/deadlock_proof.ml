type upper_bound = { tokens : Z.t; transition : string option }

type t =
  | Always_enabled of string
  | Invariant_unsatisfiable
  | State_equation_unsatisfiable
  | Invariant_cover of {
      constant : Z.t;
      terms : (int * Z.t) list;
      bounds : (int * upper_bound) list;
      lower : Z.t option;
      upper : Z.t option;
    }

type forced_prefix =
  | Terminal_prefix of string list
  | Repeating_prefix of string list * int
  | Prefix_suffix of string list * Petri.t

(* A place can become marked only if it is initially marked or some
   transition that can supply it has all its input places in the closure. *)
let prune_suffix ~check (net:Petri.t) marking =
  let possible=Array.map(fun n->Z.sign n>0)marking in
  let consumers=Array.make (Array.length marking) [] in
  let ready=Queue.create () in
  let waiting=Array.mapi(fun i (tr:Petri.transition)->
    check();
    let missing=List.fold_left(fun n (p,_)->
      if possible.(p) then n else begin
        consumers.(p)<-i::consumers.(p);n+1
      end)0 tr.pre in
    if missing=0 then Queue.add i ready;
    missing)net.transitions in
  while not(Queue.is_empty ready) do
    check();
    let event=net.transitions.(Queue.take ready) in
    List.iter(fun (p,_)->
      if not possible.(p) then begin
        possible.(p)<-true;
        List.iter(fun i->
          waiting.(i)<-waiting.(i)-1;
          if waiting.(i)=0 then Queue.add i ready)consumers.(p)
      end)event.post
  done;
  let index=Array.make (Array.length marking) (-1) and next=ref 0 in
  let places=Array.to_list(Array.mapi(fun p (place:Petri.place)->
    if not possible.(p) then None else begin
      index.(p)<- !next;incr next;
      Some{place with initial=marking.(p)}
    end)net.places) |>List.filter_map Fun.id |>Array.of_list in
  let map arcs=List.map(fun (p,w)->index.(p),w)arcs in
  let transitions=Array.to_list(Array.mapi(fun i (tr:Petri.transition)->
    check();
    if waiting.(i)=0 then Some(Petri.Arcs.transition tr.id (map tr.pre) (map tr.post))
    else None)net.transitions) |>List.filter_map Fun.id |>Array.of_list in
  let metadata=if Array.length places=Array.length net.places then net.metadata else [] in
  Petri.{places;transitions;metadata}

let forced_prefix ~check (net:Petri.t) =
  let exception Branch in
  let enabled marking =
    let firing=ref None in
    Array.iter(fun tr->
      check();
      if Petri.enabled tr marking then
        if Option.is_some !firing then raise Branch else firing:=Some tr)net.transitions;
    !firing in
  let seen=Hashtbl.create 32 in
  let suffix marking reverse =
    if reverse=[] then None
    else Some(Prefix_suffix(List.rev reverse,prune_suffix ~check net marking)) in
  let limit=min 128 (262_144/max 1 (Array.length net.places)) in
  let rec follow depth marking reverse =
    if depth=limit then suffix marking reverse else
    match Hashtbl.find_opt seen marking with
    | Some entry->Some(Repeating_prefix(List.rev reverse,entry))
    | None->
      Hashtbl.add seen marking depth;
      match enabled marking with
      | None when reverse=[]->None
      | None->Some(Terminal_prefix(List.rev reverse))
      | Some tr->follow (depth+1) (Petri.fire tr marking)(tr.id::reverse)
      | exception Branch->suffix marking reverse in
  follow 0 (Petri.initial net) []

(* A token can be drained into terminal places if one transition consuming
   only that token produces tokens that can themselves be drained. The
   reverse worklist chooses acyclic derivations even in a cyclic net. *)
let drain_tokens ~check (net:Petri.t) =
  let transitions=net.transitions and initial=Petri.initial net in
  let n=Array.length initial in
  if not(Array.for_all(fun (tr:Petri.transition)->
    check();
    match tr.pre with [_,weight]->Z.equal weight Z.one | _->false)transitions)
  then None else
  let consumers=Array.make n false and producers=Array.make n [] in
  let missing=Array.map(fun (tr:Petri.transition)->List.length tr.post)transitions in
  let chosen=Array.make n None and drainable=Array.make n false in
  let ready=Queue.create () in
  let mark place transition =
    if not drainable.(place) then begin
      drainable.(place)<-true;
      chosen.(place)<-transition;
      Queue.add place ready
    end in
  let input=Array.map(fun (tr:Petri.transition)->fst(List.hd tr.pre))transitions in
  Array.iteri(fun event (tr:Petri.transition)->
    check();
    consumers.(input.(event))<-true;
    List.iter(fun (place,_)->producers.(place)<-event::producers.(place))tr.post)transitions;
  Array.iteri(fun place used->if not used then mark place None)consumers;
  Array.iteri(fun event left->if left=0 then mark input.(event) (Some event))missing;
  while not(Queue.is_empty ready) do
    check();
    List.iter(fun event->
      missing.(event)<-missing.(event)-1;
      if missing.(event)=0 then mark input.(event) (Some event))
      producers.(Queue.take ready)
  done;
  let pending=ref [] in
  Array.iteri(fun place count->
    if Z.sign count>0 then pending:=place::!pending)initial;
  if not(List.for_all (Array.get drainable) !pending) then None else
  (* Limit the retained trace, including copies of the marking. *)
  let rec replay remaining marking firings markings = function
    | []->
      if Array.exists(fun tr->check();Petri.enabled tr marking)transitions then None
      else Some(List.rev firings,List.rev markings)
    | place::tail->
      check();
      match chosen.(place) with
      | None->replay remaining marking firings markings tail
      | Some _ when Z.sign marking.(place)=0->replay remaining marking firings markings tail
      | Some _ when remaining=0->None
      | Some event->
        let tr=transitions.(event) in
        let next=Petri.fire tr marking in
        let rest=List.fold_left(fun tail (output,_)->
          if consumers.(output) then output::tail else tail)tail tr.post in
        let rest=if Z.sign next.(place)>0 then place::rest else rest in
        replay (remaining-1) next (tr.id::firings) (next::markings) rest in
  replay (min 4096 (1_000_000/max 1 n)) initial [] [initial] !pending

(* In a unit-coefficient invariant, including a place on one side of an
   effect forces inclusion of the opposite place if that side is a
   singleton. Close each initially marked seed under these implications,
   then check exact conservation on every incident transition. *)
let unit_invariant_cover ~check (net:Petri.t) =
  let n=Array.length net.places in
  let transitions=net.transitions and initial=Petri.initial net in
  if not(Array.for_all(fun (tr:Petri.transition)->
    check();List.for_all(fun (_,w)->Z.equal w Z.one)tr.pre)transitions) then None else
  let incident=Array.make n [] and implies=Array.make n [] in
  let link source target=List.iter(fun p->implies.(p)<-target::implies.(p))source in
  Array.iteri(fun event (tr:Petri.transition)->
    check();
    let negative,positive=List.partition(fun (_,delta)->Z.sign delta<0)tr.delta in
    let negative=List.map fst negative and positive=List.map fst positive in
    (match negative with [p]->link positive p | _->());
    (match positive with [p]->link negative p | _->());
    List.iter(fun (place,_)->incident.(place)<-event::incident.(place))tr.delta)transitions;
  let seen=Array.make n (-1) and visited=Array.make(Array.length transitions)(-1) in
  let groups=ref [] and slots=ref(max 4096 (4*n)) in
  Array.iteri(fun seed tokens->
    check();
    if !slots>0 && Z.equal tokens Z.one then begin
      let rec close size places = function
        | []->Some(size,places)
        | _ when size >= !slots->None
        | p::rest->
          check();
          if seen.(p)=seed then close size places rest
          else if p<>seed && Z.sign initial.(p)>0 then None
          else begin
            seen.(p)<-seed;
            close (size+1) (p::places) (List.rev_append implies.(p) rest)
          end in
      match close 0 [] [seed] with
      | Some(size,places) when List.for_all(fun p->
        List.for_all(fun event->
          check();
          if visited.(event)=seed then true else begin
            visited.(event)<-seed;
            let total=List.fold_left(fun total (q,delta)->
              if seen.(q)=seed then Z.add total delta else total) Z.zero transitions.(event).delta in
            Z.equal total Z.zero
          end)incident.(p))places->
        slots:= !slots-size;
        groups:=(seed,places)::!groups
      | _->()
    end)initial;
  let values=Array.make n (-1) in
  let exception Contradiction of (string * Yojson.Safe.t) in
  let changed=ref false in
  let require reason place value =
    if values.(place)<0 then begin values.(place)<-value;changed:=true end
    else if values.(place)<>value then raise(Contradiction reason) in
  let restrict_guard (tr:Petri.transition) =
    let rec missing candidate = function
      | []->
        let reason="transition",`String tr.id in
        (match candidate with None->raise(Contradiction reason) | Some p->require reason p 0)
      | (p,_)::rest->
        match values.(p),candidate with
        | 0,_->()
        | 1,_->missing candidate rest
        | _,None->missing (Some p) rest
        | _,Some _->() in
    missing None tr.pre in
  let restrict_sum (seed,places) =
    let reason="invariant_seed",`String net.places.(seed).id in
    let ones,unknown,last=List.fold_left(fun (ones,unknown,last) p->
      match values.(p) with
      | 0->ones,unknown,last
      | 1->ones+1,unknown,last
      | _->ones,unknown+1,p)(0,0,-1)places in
    if ones>1 || (ones=0 && unknown=0) then raise(Contradiction reason)
    else if ones=0 && unknown=1 then require reason last 1
    else if ones=1 && unknown>0 then
      List.iter(fun p->if values.(p)<0 then require reason p 0)places in
  let rec propagate remaining =
    changed:=false;
    Array.iter(fun tr->check();restrict_guard tr)transitions;
    List.iter(fun group->check();restrict_sum group)!groups;
    if !changed && remaining>1 then propagate (remaining-1) in
  try propagate 16;None with Contradiction reason->
    Some(`Assoc["kind",`String "certified_deadlock_cover";
      "method",`String "unit_invariant_propagation";
      "conserved_sums",`Int(List.length !groups);reason])

let prove ~check (net : Petri.t) (reduction : Reduction.t) =
  let numbers = Reduction.constants reduction in
  let upper = Array.mapi (fun place bound ->
      let known = match numbers.(place) with
        | Some value -> Some value
        | None when (Reduction.invariant_bounds reduction).(place) -> Some bound
        | None -> None in
      Option.map (fun tokens -> {tokens; transition=None}) known)
      (Reduction.bounds reduction) in
  let exception Unconditional of string in
  (* A guard with one variable prerequisite gives an upper bound on that
     place in every deadlock. Constant prerequisites can be discharged here. *)
  let rec add_guard id pending = function
    | [] ->
      (match pending with
       | None -> raise (Unconditional id)
       | Some (place, tokens) ->
         let tighter = match upper.(place) with
           | None -> true
           | Some current -> Z.lt tokens current.tokens in
         if tighter then upper.(place) <- Some {tokens; transition=Some id})
    | (place, weight) :: rest ->
      match numbers.(place), pending with
      | Some value, _ when Z.geq value weight -> add_guard id pending rest
      | None, None -> add_guard id (Some (place, Z.pred weight)) rest
      | _ -> () in
  let certify constant terms =
    check ();
    let add bound contribution =
      Option.bind bound (fun bound -> Option.map (Z.add bound) contribution) in
    let lower, highest = List.fold_left (fun (lowest, highest) (place, coefficient) ->
        let low = Z.mul coefficient (Option.value ~default:Z.zero numbers.(place)) in
        let high = Option.map (fun bound -> Z.mul coefficient bound.tokens) upper.(place) in
        if Z.sign coefficient > 0 then add lowest (Some low), add highest high
        else add lowest high, add highest (Some low))
        (Some constant, Some constant) terms in
    let excludes_zero = Option.fold ~none:false ~some:(fun n -> Z.sign n > 0) lower
                        || Option.fold ~none:false ~some:(fun n -> Z.sign n < 0) highest in
    if excludes_zero then
      let bounds = List.filter_map (fun (place, _) ->
          Option.map (fun limit -> place,limit) upper.(place)) terms in
      Some (Invariant_cover {constant; terms; bounds; lower; upper=highest})
    else None in
  let affine pivot equation =
    let constant, terms, denominator = Petri_reduction.Equations.numerator equation in
    let terms = match pivot with
      | None -> terms
      | Some place -> (place, Z.neg denominator) :: terms in
    certify constant terms in
  try
    Array.iter (fun (transition : Petri.transition) ->
        check ();
        add_guard transition.id None transition.pre) net.transitions;
    let conserved_group (group : Reduction.group) =
      if group.kind = Reduction.Exclusive && group.exact then
        let terms = Array.to_list (Array.map2 (fun i coefficient -> i,coefficient)
            group.places group.coefficients) in
        certify (Z.neg group.total) terms
      else None in
    match Array.find_map conserved_group (Reduction.groups reduction) with
    | Some _ as proof -> proof
    | None ->
      match List.find_map (fun (place, eq) -> affine (Some place) eq) (Reduction.equations reduction) with
      | Some _ as proof -> proof
      | None -> List.find_map (affine None) (Reduction.residual reduction)
  with Unconditional transition -> Some (Always_enabled transition)

let prove_with_constraints ~check ~timeout (net:Petri.t) reduction =
  if Array.length net.transitions>8192 then None else
  let events=Array.to_list(Array.map(fun (tr:Petri.transition)->tr.id)net.transitions) in
  let places=Array.fold_left(fun acc (tr:Petri.transition)->
    List.fold_left(fun acc (p,_)->p::acc)acc tr.pre)[]net.transitions
    |> List.sort_uniq Int.compare in
  let encode=Property.state_equation_goals ~check net in
  Option.bind (encode (Property.Neg(Property.Fireable events)))(fun goal->
    match State_equation.exclude_with_invariants ~check ~timeout ~bounds:(Reduction.bounds reduction)
      ~certified:(Reduction.certified reduction) ~sums:(Reduction.reachable_sums reduction)
      [(),places,goal] with
    | [()]->Some Invariant_unsatisfiable | _->None)

let search_state_equation ~check ~deadline (net:Petri.t) reduction =
  let initial=Petri.initial net and events=net.transitions in
  let model=Petri.reduction_net net in
  let query ?max_firings ?blocked ~deadline () =
    State_equation.deadlock_candidate ~check ~deadline ?max_firings ?blocked model
      ~bounds:(Reduction.bounds reduction) ~certified:(Reduction.certified reduction)
      ~sums:(Reduction.marking_sums reduction) in
  let report status fields =
    Progress.write "deadlock-state-equation.json" (`Assoc(("status",`String status)::fields)) in
  let replays=ref 0 in
  (* Keep the concrete trace within a bounded number of marking cells. A
     longer firing vector can still yield a shorter deadlocking prefix. *)
  let limit=min 4096 (2_000_000/max 1 (Array.length initial)) in
  let max_firings=Z.of_int limit in
  let replay counts =
    incr replays;
    let witness=ref None in
    let on_stop marking reversed =
      if Array.exists(fun event->check();Petri.enabled event marking)events then false else
      let length=List.fold_left(fun n (_,count)->Z.add n count)Z.zero reversed in
      if Z.gt length max_firings then false else begin
        let transition=Property.transition_lookup net in
        let firings,markings=List.fold_left(fun (path,markings) (id,count)->
          let event=transition id in
          let rec fire n path markings =
            if n=0 then path,markings else begin
              check();
              fire (n-1) (id::path) (Petri.fire event (List.hd markings)::markings)
            end in
          fire (Z.to_int count) path markings
        )([], [initial])(List.rev reversed) in
        if List.hd markings<>marking then Status.fail Internal_error "deadlock replay marking mismatch";
        witness:=Some(List.rev firings,List.rev markings);
        true
      end in
    Explicit.schedule_firings ~on_stop ~check ~deadline:(min deadline (Unix.gettimeofday()+.0.5))
      net initial counts ~observe:(fun _ _->false);
    !witness in
  let rec search retries blocked =
    if retries=0 || Unix.gettimeofday()>=deadline || limit=0 then None else
    match query ~max_firings ~blocked ~deadline () with
    | State_equation.Candidate counts->
      (match replay counts with Some _ as witness->witness
       | None->search (retries-1) (counts::blocked))
    | State_equation.Excluded | State_equation.Unknown->None in
  let finish witness =
    report (if Option.is_some witness then "witness" else "inconclusive") ["candidates",`Int !replays];
    None,witness in
  report "checking" [];
  match query ~deadline:(min deadline (Unix.gettimeofday()+.8.)) () with
  | State_equation.Excluded->report "excluded" [];Some State_equation_unsatisfiable,None
  | State_equation.Candidate counts->
    finish(match replay counts with Some _ as witness->witness | None->search 3 [counts])
  | State_equation.Unknown->finish(search 3 [])

let to_json net proof =
  let integer n = `String (Z.to_string n) in
  let optional_number = function None -> `Null | Some n -> integer n in
  let place i = `String net.Petri.places.(i).id in
  let details = match proof with
    | Invariant_unsatisfiable -> ["method",`String "invariant_guard_constraints"]
    | State_equation_unsatisfiable -> ["method",`String "deadlock_state_equation"]
    | Always_enabled transition -> ["always_enabled", `String transition]
    | Invariant_cover {constant; terms; bounds; lower; upper} ->
      ["invariant", `Assoc [
        "constant", integer constant;
        "terms", `List (List.map (fun (i,c) ->
            `Assoc ["place", place i; "coefficient", integer c]) terms)];
       "upper_bounds", `List (List.map (fun (i,bound) ->
           `Assoc ["place", place i; "tokens", integer bound.tokens;
                   "transition", Option.fold ~none:`Null ~some:(fun id -> `String id) bound.transition]) bounds);
       "lower_in_deadlock", optional_number lower;
       "upper_in_deadlock", optional_number upper] in
  `Assoc (("kind", `String "certified_deadlock_cover") :: details)
