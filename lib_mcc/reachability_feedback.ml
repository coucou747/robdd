open Property

type t = {
  net : Petri.t;
  place : string -> int;
  lower : Z.t array;
  upper : Z.t option array;
  dead : (string, unit) Hashtbl.t;
  mutable total : Z.t option;
  mutable forbidden : formula list;
}

let create net =
  let count=Array.length net.Petri.places in
  {net;place=Property.place_lookup net;lower=Array.make count Z.zero;
   upper=Array.make count None;dead=Hashtbl.create 16;total=None;forbidden=[]}

let require_bound lower upper =
  if Z.gt lower upper then
    Status.fail Internal_error "reachability certificate contradicts the initial marking"

let cap_total facts cap =
  let initial=Array.fold_left(fun n (p:Petri.place)->Z.add n p.initial)Z.zero facts.net.places in
  require_bound initial cap;
  facts.total<-Some(Option.fold ~none:cap ~some:(Z.min cap)facts.total)

let total_bound facts = facts.total

let sum_bounds facts =
  match facts.total with
  | None->[]
  | Some total->[Array.init (Array.length facts.upper) Fun.id,total]

(* A refuted reachability target is absent from every reachable marking. *)
let forbid facts target =
  let upper id n =
    let p=facts.place id in
    require_bound facts.net.places.(p).initial n;
    facts.upper.(p)<-Some(Option.fold ~none:n ~some:(Z.min n)facts.upper.(p)) in
  let lower id n =
    let p=facts.place id in
    require_bound n facts.net.places.(p).initial;
    facts.lower.(p)<-Z.max n facts.lower.(p) in
  let remember target=
    if not(List.mem target facts.forbidden) then
      facts.forbidden<-target::facts.forbidden in
  let learn = function
    | Le(Constant n,Tokens [id])->upper id (Z.pred n)
    | Le(Constant n,Tokens ids) as target
      when List.length ids=Array.length facts.upper
        && List.length (List.sort_uniq String.compare ids)=List.length ids->
      cap_total facts (Z.pred n);
      remember target
    | Neg(Le(Tokens [id],Constant n))->upper id n
    | Le(Tokens [id],Constant n) as target->lower id (Z.succ n);remember target
    | Neg(Le(Constant n,Tokens [id])) as target->lower id n;remember target
    | Fireable ids->List.iter(fun id->Hashtbl.replace facts.dead id ())ids
    | (True|False)->()
    | target->remember target in
  Property_optimization.absent_parts learn target

let invariants facts rewrite =
  List.rev_map(fun target->rewrite (Neg target))facts.forbidden

let learn_ltl ~remember facts formula answer =
  let rec learn = function
    | AG condition when marking_predicate condition->
      if remember condition then forbid facts (Neg condition)
    | And formulas->List.iter learn formulas
    | _->() in
  if answer then learn formula

let simplify facts formula =
  let rec rewrite f =
    if List.mem f facts.forbidden then False
    else if List.mem (Neg f) facts.forbidden then True
    else match f with
    | Neg f->(match rewrite f with True->False | False->True | f->Neg f)
    | And fs->And(List.map rewrite fs)
    | Or fs->Or(List.map rewrite fs)
    | EX f->EX(rewrite f) | AX f->AX(rewrite f)
    | EF f->EF(rewrite f) | AF f->AF(rewrite f)
    | EG f->EG(rewrite f) | AG f->AG(rewrite f)
    | EU(a,b)->EU(rewrite a,rewrite b) | AU(a,b)->AU(rewrite a,rewrite b)
    | atom->atom in
  if facts.forbidden=[] then formula else rewrite formula

(* These targets are upward closed, so a completed backward coverability
   search can prove that they are unreachable even on an unbounded net. *)
let demands ?(multi_place=true) ~check ~transition facts target =
  let exception Too_many_demands in
  let limit=128 in
  let bounded goals =
    let goals=List.sort_uniq compare goals in
    if List.length goals>limit then raise Too_many_demands;
    goals in
  let rec combine a b=match a,b with
    | [],rest | rest,[]->rest
    | (p,n)::ps,(q,m)::qs when p=q->(p,Z.max n m)::combine ps qs
    | (p,n)::ps,(q,_)::_ when p<q->(p,n)::combine ps b
    | _,(q,m)::qs->(q,m)::combine a qs in
  let sum ids minimum =
    let places=List.map facts.place ids |> List.sort_uniq Int.compare in
    if List.length places<>List.length ids || List.length places>8 || not(Z.fits_int minimum)
       || Z.gt minimum (Z.of_int 8) then None
    else begin
      let demands=ref [] and count=ref 0 in
      let add atoms=
        incr count;
        if !count>limit then raise Too_many_demands;
        demands:=List.rev atoms::!demands in
      let rec distribute atoms remaining = function
        | []->if remaining=0 then add atoms
        | [position]->
          add (if remaining=0 then atoms else (position,Z.of_int remaining)::atoms)
        | position::rest->
          for n=0 to remaining do
            check();
            distribute (if n=0 then atoms else (position,Z.of_int n)::atoms) (remaining-n) rest
          done in
      distribute [] (max 0 (Z.to_int minimum)) places;
      Some(List.rev !demands)
    end in
  let rec collect formula =
    check();
    match formula with
    | True->Some [[]]
    | False->Some []
    | Neg(Neg formula)->collect formula
    | Neg(And fs) when multi_place->collect (Or(List.map(fun f->Neg f)fs))
    | Neg(Or fs) when multi_place->collect (And(List.map(fun f->Neg f)fs))
    | Le(Constant n,Tokens [id]) when Z.sign n>0->Some [[facts.place id,n]]
    | Neg(Le(Tokens [id],Constant n)) when Z.sign n>=0->Some [[facts.place id,Z.succ n]]
    | Le(Constant n,Tokens ids) when multi_place->sum ids n
    | Neg(Le(Tokens ids,Constant n)) when multi_place->sum ids (Z.succ n)
    | Fireable ids->Some(bounded(List.map(fun id->check();(transition id).Petri.pre)ids))
    | Or formulas->List.fold_left(fun previous formula->
        Option.bind previous(fun goals->Option.map(fun rest->bounded(goals@rest))(collect formula))
      )(Some [])formulas
    | And formulas->List.fold_left(fun previous formula->
        Option.bind previous(fun goals->Option.map(fun rest->
          if List.length goals*List.length rest>limit then raise Too_many_demands;
          bounded(List.concat_map(fun a->List.map(combine a)rest)goals)
        )(collect formula))
      )(Some [[]])formulas
    | _->None in
  try collect target with Too_many_demands->None

let certified_bounds facts =
  Array.to_list(Array.mapi(fun p (place:Petri.place)->
    let upper=match facts.upper.(p),facts.total with
      | Some local,Some total->Some(Z.min local total)
      | Some cap,None | None,Some cap->Some cap
      | None,None->None in
    Option.map(fun cap->place.id,cap)upper)facts.net.places)
  |> List.filter_map Fun.id

let reduce ~check facts =
  if Hashtbl.length facts.dead=0 && facts.forbidden=[] &&
     Option.is_none facts.total && not(Array.exists Option.is_some facts.upper) then None else
  let net=facts.net in
  let guard_deadline=Unix.gettimeofday()+.0.25 in
  let exception Guard_budget in
  let check_guard ()=check();if Unix.gettimeofday()>=guard_deadline then raise Guard_budget in
  let translate=Property.marking_constraint ~check:check_guard net in
  let predicates=List.filter_map(fun predicate->
    if Unix.gettimeofday()>=guard_deadline then None
    else try translate predicate with Guard_budget->None)(invariants facts Fun.id) in
  (* To discard a transition, falsify a reachable invariant on every marking
     satisfying its precondition. Independent token intervals overapproximate
     those markings, so an undecidable comparison keeps the transition. *)
  let contradictory_guard pre =
    let lower p=match List.assoc_opt p pre with
      | None->facts.lower.(p) | Some n->Z.max n facts.lower.(p) in
    let upper p=match facts.upper.(p),facts.total with
      | Some a,Some b->Some(Z.min a b)
      | Some n,None | None,Some n->Some n | None,None->None in
    let rec decide positive = function
      | Symbolic.All fs->
        if positive then List.for_all (decide true)fs else List.exists (decide false)fs
      | Symbolic.Any fs->
        if positive then List.exists (decide true)fs else List.for_all (decide false)fs
      | Symbolic.Not f->decide (not positive) f
      | Symbolic.At_most(cap,terms)->
        let endpoint=List.fold_left(fun endpoint (p,w)->
          check_guard();
          let count=if (Z.sign w<0)=positive then Some(lower p) else upper p in
          Option.bind endpoint(fun sum->Option.map(fun n->Z.add sum (Z.mul n w))count)
        )(Some Z.zero)terms in
        Option.fold ~none:false ~some:(fun n->(Z.leq n cap)=positive)endpoint in
    if predicates=[] || Unix.gettimeofday()>=guard_deadline then false else
    try List.exists (decide false)predicates with Guard_budget->false in
  let renumber=Array.make (Array.length net.places) (-1) in
  let constants=Hashtbl.create 16 and kept=ref 0 in
  let places=Array.to_list(Array.mapi(fun p (place:Petri.place)->
    check();
    if facts.upper.(p)=Some facts.lower.(p) then begin
      Hashtbl.add constants place.id facts.lower.(p);
      None
    end else begin
      renumber.(p)<- !kept;
      incr kept;
      Some place
    end)net.places) |> List.filter_map Fun.id |> Array.of_list in
  let arcs terms=List.filter_map(fun (p,n)->
    if renumber.(p)<0 then None else Some(renumber.(p),n))terms in
  let removed=ref 0 in
  let transitions=Array.to_list net.transitions |> List.filter_map(fun (tr:Petri.transition)->
    check();
    if Hashtbl.mem facts.dead tr.id ||
       List.exists(fun (p,n)->Option.fold ~none:false ~some:(fun cap->Z.gt n cap)facts.upper.(p))tr.pre ||
       Option.fold ~none:false ~some:(fun cap->
         Z.gt (List.fold_left(fun sum (_,n)->Z.add sum n)Z.zero tr.pre)cap)facts.total ||
       contradictory_guard tr.pre ||
       List.exists(fun (p,_)->renumber.(p)<0)tr.delta
    then begin
      Hashtbl.replace facts.dead tr.id ();
      incr removed;
      None
    end else if Hashtbl.length constants=0 then Some tr
    else Some(Petri.Arcs.transition tr.id (arcs tr.pre) (arcs tr.post))) |> Array.of_list in
  if !removed=0 && Hashtbl.length constants=0 then None else
  let rewrite formula=Property_optimization.rewrite ~check
    ~dead:(Hashtbl.mem facts.dead) ~constant:(Hashtbl.find_opt constants) formula in
  Some(Petri.{places;transitions;metadata=[]},rewrite,
    ["constant_places",`Int(Hashtbl.length constants);"dead_transitions",`Int !removed])
