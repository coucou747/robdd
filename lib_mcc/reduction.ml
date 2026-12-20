(* Structural reductions with exact certificates and bounded discovery. *)
type kind = Counter | Exclusive
type group = { places:int array; coefficients:Z.t array; kind:kind; exact:bool; total:Z.t }
type counter = { step:Z.t; residue:Z.t }
type t = { groups:group array;
           equations:(int * Petri_reduction.Equations.affine) list;
           residual:Petri_reduction.Equations.affine list; constants:Z.t option array; bounds:Z.t array; counters:counter array;
           certified:bool array; invariant_bounds:bool array; initial_floor:bool array;
           reachable_sums:(int array * Z.t) list;
           marking_sums:Marking_facts.sum list;
           retained_guards:int list;
           repeated_firing_floor:bool array;
           transition_representative:int array; disabled_transitions:bool array;
           invariant_rank:int; positive_invariant_search_complete:bool; completed_invariants:int;
           before:Z.t; after:Z.t; tightened:int; certificates:int; searched:int; truncated:bool }
let groups reduction = reduction.groups
let equations reduction = reduction.equations
let residual reduction = reduction.residual
let constants reduction = reduction.constants
let bounds reduction = reduction.bounds
let counters reduction = reduction.counters
let certified reduction = reduction.certified
let invariant_bounds reduction = reduction.invariant_bounds
let reachable_sums reduction = reduction.reachable_sums
let marking_sums reduction = reduction.marking_sums
let completed_invariants reduction = reduction.completed_invariants
let retained_guards reduction = reduction.retained_guards
let initial_floor reduction = reduction.initial_floor
let repeated_firing_floor reduction = reduction.repeated_firing_floor
let transition_representative reduction = reduction.transition_representative
let disabled_transitions reduction = reduction.disabled_transitions
let before reduction = reduction.before
let after reduction = reduction.after
let with_group_order reduction groups = { reduction with groups }

let attained_initial_total ?(check=ignore) (net:Petri.t) reduction =
  let initial=Array.fold_left (fun sum (p:Petri.place)->Z.add sum p.initial) Z.zero net.places in
  let bounds=Array.mapi(fun p bound->
    if reduction.certified.(p) || reduction.invariant_bounds.(p) then Some bound else None) reduction.bounds in
  let individual=Array.fold_left(fun total bound->
    Option.bind total(fun total->Option.map(Z.add total)bound))(Some Z.zero)bounds in
  if individual=Some initial then Some initial else
  (* Disjoint conservation laws can certify the total even when the sum of
     individual bounds is loose, e.g. one token moving within each pair. *)
  match Marking_facts.total_upper ~check ~bounds reduction.marking_sums with
  | Some upper when Z.equal upper initial->Some initial
  | _->None

let width encoding bound =
 if Z.equal bound Z.zero then Z.zero else
 if encoding="one-hot" then Z.succ bound else Z.of_int(Z.numbits bound)
let counter_at_most counter limit=Z.fdiv (Z.sub limit counter.residue) counter.step
let counter_bound counter bound=Z.max Z.zero (counter_at_most counter bound)
let counter_value counter tokens=Z.divexact (Z.sub tokens counter.residue) counter.step
let counter_delta counter delta=Z.divexact delta counter.step
let sum ids get=Array.fold_left(fun n i->Z.add n (get i)) Z.zero ids
let prove effects ids =
 let variation=Hashtbl.create 8 in
 Array.iter(fun i->List.iter(fun (t,d)->
   let current=Option.value ~default:Z.zero (Hashtbl.find_opt variation t) in
   let next=Z.add current d in
   if Z.sign next=0 then Hashtbl.remove variation t else Hashtbl.replace variation t next
 )effects.(i))ids;
 let exact=Hashtbl.length variation=0 in
 let nonincreasing=Hashtbl.to_seq_values variation |> Seq.for_all(fun d->Z.sign d<=0) in
 nonincreasing,exact

let place_effects net =
 let effects=Array.make(Array.length net.Petri.places)[] in
 Array.iteri(fun t (tr:Petri.transition)->
   List.iter(fun (i,d)->effects.(i)<-(t,d)::effects.(i))tr.delta)net.transitions;
 effects

let unit_sum_cap bounds (equation:Petri_reduction.Equations.affine) =
 if Q.sign equation.constant=0 && equation.terms<>[] &&
    List.for_all(fun (_,weight)->Q.equal weight Q.one)equation.terms then
   Some(List.fold_left(fun total (p,_)->Z.add total bounds.(p))Z.zero equation.terms)
 else None

let implied_bounds reduction =
 let implied=Array.make (Array.length reduction.bounds) false in
 List.iter(fun (place,equation)->
   implied.(place)<-Option.fold ~none:false ~some:(fun cap->Z.leq cap reduction.bounds.(place))
     (unit_sum_cap reduction.bounds equation))reduction.equations;
 implied

(* A monotone unit counter can be the sum of several bounded places with
   disjoint increment events. Index by event so unrelated places are skipped. *)
let monotone_counter_sums ~check net ~effects ~initial ~stored ~pivot ~bounded =
 let needs_value=Array.make (Array.length initial) false in
 let increments=Array.make (Array.length net.Petri.transitions) [] in
 let unit_increments changes=List.for_all(fun (_,delta)->Z.equal delta Z.one)changes in
 Array.iter(fun (tr:Petri.transition)->
   check();
   List.iter(fun (p,need)->if not(Z.equal need Z.one) then needs_value.(p)<-true)tr.pre
 )net.transitions;
 Array.iteri(fun p changes->
   check();
   if Z.equal initial.(p) Z.zero && stored.(p) && bounded.(p) && unit_increments changes then
     List.iter(fun (t,_)->increments.(t)<-p::increments.(t))changes)effects;
 let work=ref 200_000 in
 let exception Budget in
 let spend ()=decr work;if !work<0 then raise Budget in
 let inputs=Array.make (Array.length initial) false and sums=ref [] in
 let covered=Array.make (Array.length increments) false in
 let module E=Petri_reduction.Equations in
 (try Array.iteri(fun p changes->
   check();
   if pivot p && stored.(p) && not inputs.(p) && not needs_value.(p)
      && Z.equal initial.(p) Z.zero && List.length changes>=2 && unit_increments changes then begin
     let remaining=Hashtbl.create (List.length changes) in
     List.iter(fun (t,_)->spend();Hashtbl.add remaining t ())changes;
     let fits q=q<>p && stored.(q) &&
       List.for_all(fun (t,_)->spend();not covered.(t) && Hashtbl.mem remaining t)effects.(q) in
     let rec cover terms = function
       | [] -> Some terms
       | (t,_)::rest when covered.(t) -> cover terms rest
       | (t,_)::rest ->
         check();
         let best=List.fold_left(fun best q->
           spend();
           if fits q then
             let key=List.length effects.(q),q in
             match best with None->Some key | Some current->Some(max key current)
           else best)None increments.(t) in
         Option.bind best (fun (_,q)->
           List.iter(fun (event,_)->covered.(event)<-true)effects.(q);
           cover (q::terms) rest) in
     let result=cover [] changes in
     List.iter(fun (t,_)->covered.(t)<-false)changes;
     match result with
     | Some (_::_::_ as parts) ->
       let terms=List.sort Int.compare parts |> List.map(fun q->q,Q.one) in
       let equation=E.{constant=Q.zero;terms} in
       if not(E.verify ~initial ~effects (Some p) equation) then
         Status.fail Internal_error "invalid monotone counter reconstruction";
       List.iter(fun q->inputs.(q)<-true)parts;
       stored.(p)<-false;
       sums:=(p,equation)::!sums
     | _->()
   end)effects with Budget->());
 List.rev !sums

module Transitions = Set.Make(Int)

let nonincreasing_unit_group ~spend ~eligible ~initial ~effects
    ~max_places ~reverse_ties negative seed =
 let members=Hashtbl.create 16 and delta=Hashtbl.create 16 in
 let positive=ref Transitions.empty and total=ref Z.zero and ids=ref [] in
 let current t=Option.value ~default:Z.zero (Hashtbl.find_opt delta t) in
 let insert place =
   Hashtbl.add members place ();
   ids:=place::!ids;
   total:=Z.add !total initial.(place);
   List.iter(fun (t,d)->
     spend();
     let next=Z.add (current t) d in
     Hashtbl.replace delta t next;
     positive:=(if Z.sign next>0 then Transitions.add else Transitions.remove)t !positive
   )effects.(place) in
 let score place=List.fold_left(fun score (t,d)->
   spend();
   let before=current t in
   Z.add score (Z.sub (Z.max Z.zero (Z.add before d)) (Z.max Z.zero before))
 )Z.zero effects.(place) in
 let rec close ()=match Transitions.min_elt_opt !positive with
   | None->Some !ids,false
   | Some t when Hashtbl.length members<max_places->
     let best=List.fold_left(fun best place->
       spend();
       if Hashtbl.mem members place || not(eligible place)
          || Z.gt (Z.add !total initial.(place)) Z.one then best
       else
         let cost=score place in
         match best with
         | Some (other,previous) when Z.lt other cost ||
             (Z.equal other cost && (if reverse_ties then previous>=place else previous<=place))->best
         | _->Some(cost,place)
     )None negative.(t) in
     (match best with None->None,false | Some(_,place)->insert place;close())
   | Some _->None,true in
 insert seed;close()

let discover_exclusive ~check ~add ~covered ~eligible ~initial ~effects negative =
 let n=Array.length effects in
 let arcs=Array.fold_left(fun total place->total + List.length place)0 effects in
 let remaining=ref(max 50_000 (8 * min 1_000_000 arcs)) in
 let searched=ref 0 and truncated=ref false in
 let exception Work_limit in
 let spend () =
   if !remaining=0 then raise Work_limit;
   decr remaining;
   if !remaining land 4095=0 then check() in
 (* Start at marked places, then use PNML order for the remaining candidates. *)
 (try
    List.iter(fun marked->
      for place=0 to n-1 do
        if not covered.(place) && eligible place
           && (if marked then Z.equal initial.(place) Z.one else Z.equal initial.(place) Z.zero)
        then begin
          incr searched;spend();check();
          let group,limited=nonincreasing_unit_group ~spend ~eligible ~initial ~effects
            ~max_places:64 ~reverse_ties:false negative place in
          if limited then truncated:=true;
          Option.iter add group
        end
      done
    )[true;false]
  with Work_limit->truncated:=true);
 !searched,!truncated

let negative_effects ~check net =
 Array.map(fun (tr:Petri.transition)->
   check();List.filter_map(fun (place,delta)->if Z.sign delta<0 then Some place else None)tr.delta
 ) net.Petri.transitions

(* Find a lifecycle whose outstanding work is bounded by a control token.
   One control place is persistent. Activity after entering that phase may
   produce orphan replies, so keep the payload separate from completion places. *)
let guarded_exclusive_groups ~check (net:Petri.t) ~effects ~negative ~initial controls =
 let controls=List.filter(fun (members,total,_)->
   Z.equal total Z.one && Array.length members<=32)controls in
 if controls=[] then [] else
 let places=Array.length net.places in
 let budget=ref 2_000_000 in
 let exception Limit in
 let spend ()=
   if !budget=0 then raise Limit;
   decr budget;
   if !budget land 1023=0 then check() in
 let result=ref [] in
 (try
 let persistent=Array.map(List.for_all(fun (_,delta)->Z.sign delta>0))effects in
 let pre=Array.map(fun (t:Petri.transition)->
   List.filter_map(fun (p,w)->if Z.sign w>0 then Some p else None)t.pre)net.transitions in
 let positive=Array.map(List.filter_map(fun (t,d)->if Z.sign d>0 then Some t else None))effects in
 (* An initially empty place can require a persistent guard on every
    producer. Once produced, that guard stays true while the token exists. *)
 let prerequisites=Array.mapi(fun p producers->
   spend();
   match producers with
   | first::rest when Z.equal initial.(p) Z.zero->
     List.filter(fun guard->persistent.(guard) && List.for_all(fun t->
       spend();List.mem guard pre.(t))rest)pre.(first)
   | _->[])positive in
 let explore control phase terminal exits =
   let needs_terminal t=List.exists(fun p->p=terminal || List.mem terminal prerequisites.(p))pre.(t) in
   let lifetime=Hashtbl.create 32 and finish=Hashtbl.create (List.length exits) in
   let pending=Queue.create () in
   let insert p=
     if not(Hashtbl.mem lifetime p) then begin
       Hashtbl.add lifetime p ();Queue.add p pending
     end in
   List.iter(fun p->Hashtbl.replace finish p ();insert p)exits;
   let exception Rejected in
   try
     while not(Queue.is_empty pending) do
       spend();
       if Hashtbl.length lifetime>256 then raise Rejected;
       let p=Queue.take pending in
       List.iter(fun t->
         spend();
         if not(needs_terminal t) && Z.sign(Petri.delta net.transitions.(t) phase)<=0 then begin
           let payers=List.filter(fun q->not control.(q))negative.(t) in
           if not(List.exists(Hashtbl.mem lifetime)payers) then
             match payers with
             | [payer]->insert payer
             | _->
               (* An initially marked resource can be consumed alongside the
                  empty message slot. Prefer the latter as a lifetime place. *)
               (match List.filter(fun q->Z.equal initial.(q) Z.zero)payers with
                | [payer]->insert payer
                | _->raise Rejected)
         end)positive.(p)
     done;
     let payload=Hashtbl.to_seq_keys lifetime |> Seq.filter(fun p->not(Hashtbl.mem finish p))
       |> List.of_seq |> List.sort Int.compare |> Array.of_list in
     if Array.length payload>=4 then begin
       let present=not(Z.equal initial.(terminal) Z.zero) in
       let total=Hashtbl.fold(fun p () n->Z.add n initial.(p))lifetime Z.zero in
       if (if present then not(Z.equal (sum payload (Array.get initial)) Z.zero)
           else Z.gt total initial.(phase)) then raise Rejected;
       let changes=Hashtbl.create 64 in
       let add_changes p payload=
         List.iter(fun (t,d)->
           spend();
           let life,work=Option.value ~default:(Z.zero,Z.zero)(Hashtbl.find_opt changes t) in
           Hashtbl.replace changes t (Z.add life d,if payload then Z.add work d else work)
         )effects.(p) in
       Hashtbl.iter(fun p ()->add_changes p (not(Hashtbl.mem finish p)))lifetime;
       List.iter(fun (t,_)->if not(Hashtbl.mem changes t) then Hashtbl.add changes t (Z.zero,Z.zero))
         (effects.(phase)@effects.(terminal));
       Hashtbl.iter(fun t (life,work)->
         spend();
         let tr=net.transitions.(t) in
         (* A positive guard on any other control place rules out the
            persistent phase, because the whole control group has capacity 1. *)
         let outside=List.exists(fun p->p<>terminal && control.(p))pre.(t) in
         if not outside && Z.sign work>0 then raise Rejected;
         if not(needs_terminal t) then begin
           if Z.sign(Petri.delta tr terminal)>0 then begin
             (* Entering the persistent phase requires either an empty
                waiting phase or a completion token consuming its capacity. *)
             let no_payload=List.exists(fun p->
               (control.(p) && p<>phase && p<>terminal) || Hashtbl.mem finish p)pre.(t) in
             if not no_payload || Z.sign work>0 then raise Rejected
           end else if Z.gt life (Petri.delta tr phase) then raise Rejected
         end)changes;
       result:=payload::!result
     end
   with Rejected->() in
 List.iter(fun (members,_,_)->
   let control=Array.make places false in
   Array.iter(fun p->control.(p)<-true)members;
   Array.iter(fun terminal->
     if persistent.(terminal) && positive.(terminal)<>[] then
       Array.iter(fun phase->
         spend();
         if phase<>terminal && positive.(phase)<>[] then begin
           let exits=List.concat_map(fun (t,d)->
             if Z.sign d<0 then List.filter(fun p->not control.(p))negative.(t) else [])effects.(phase)
             |> List.sort_uniq Int.compare in
           if exits<>[] then explore control phase terminal exits
         end)members)members)controls
  with Limit->());
 List.rev !result

let targeted_place_bounds ?(workers=1) ?(on_group=(fun _ _->())) ~check ~deadline net targets =
 if targets=[] || Unix.gettimeofday()>=deadline then [] else
 let initial=Petri.initial net and effects=place_effects net in
 let negative=negative_effects ~check net in
 let known=Hashtbl.create (List.length targets) in
 let targets=List.sort_uniq Int.compare targets in
 let search ~limit place =
   let exception Work_limit in
   let work=ref 0 in
   let spend () =
     incr work;
     if !work land 1023=0 then begin
       check();
       if Unix.gettimeofday()>=limit then raise Work_limit
     end in
   let close reverse_ties =
     fst(nonincreasing_unit_group ~spend ~eligible:(fun _->true) ~initial ~effects
       ~max_places:(Array.length initial) ~reverse_ties negative place) in
   if Unix.gettimeofday()>=limit then None else
   try
     let group=match close false with Some _ as group->group | None->close true in
     Option.bind group (fun members->
       let members=Array.of_list members in
       (* Prove the bound against every real transition effect before using it. *)
       if fst(prove effects members) then Some(members,sum members (Array.get initial))
       else None)
   with Work_limit->None in
 let accept (members,bound) =
   on_group members bound;
   Array.iter(fun p->Hashtbl.replace known p
     (match Hashtbl.find_opt known p with None->bound | Some old->Z.min old bound))members in
 let lanes=Mcc_domains.count ~workers ~jobs:(List.length targets) in
 let candidates=List.filter(fun place->Z.leq initial.(place) Z.one)targets in
 let rec batch count remaining pending found = match pending with
   | []->Array.of_list(List.rev found),remaining,[]
   | _ when count=lanes->Array.of_list(List.rev found),remaining,pending
   | place::tail when Hashtbl.mem known place->batch count (remaining-1) tail found
   | place::tail->batch (count+1) (remaining-1) tail (place::found) in
 let rec visit remaining pending =
   check();
   let now=Unix.gettimeofday() in
   if remaining>0 && now<deadline then begin
     let jobs,left,tail=batch 0 remaining pending [] in
     let count=Array.length jobs in
     if count>0 then begin
       let limit=now+.(deadline-.now)*.float_of_int count/.float_of_int (count+left) in
       Mcc_domains.init ~workers:count count (fun i->search ~limit jobs.(i))
       |> Array.iter (Option.iter accept);
       visit left tail
     end
   end in
 visit (List.length candidates) candidates;
 List.filter_map(fun place->Option.map(fun bound->place,bound)(Hashtbl.find_opt known place))targets

let one_safe reduction =
 Array.for_all2(fun bound certified->certified && Z.leq bound Z.one)
   reduction.bounds reduction.invariant_bounds

let analyze ?(check=(fun()->())) ?floor_bounds ?(certified_bounds=[]) ?(certified_sums=[]) ?(guard_seeds=[])
    ?marking_certificates net config =
 let marking_certificates=Option.value ~default:config.Config.auto_strat marking_certificates in
 let n=Array.length net.Petri.places in
 let original=Petri.reduction_net net in
 let structural=Petri_reduction.Engine.reduce ~check ~workers:config.Config.workers original in
 let floor_bounds=match floor_bounds with
  | None->Array.make n config.Config.bound
  | Some bounds when Array.length bounds=n->bounds
  | Some _->invalid_arg "Reduction.analyze: floor bounds length mismatch" in
 let mapping=structural.Petri_reduction.Engine.property_mapping in
 let constants_by_id=Petri_reduction.Engine.index mapping.constant_places in
 let place_index=Hashtbl.create n in
 Array.iteri(fun i (p:Petri.place)->Hashtbl.add place_index p.id i)net.places;
 let constants=Array.map(fun (p:Petri.place)->Hashtbl.find_opt constants_by_id p.id)net.places in
 let known=Array.map Option.is_some constants in
 (* An uncertified domain must at least contain the given initial marking.
    This is a starting domain, not a boundedness certificate: overflow checks
    remain mandatory. Explicit uniform limits retain their original meaning. *)
 let bounds=Array.init n(fun i->match constants.(i) with
   | None->if config.Config.bounds="uniform" then config.bound else Z.max floor_bounds.(i) net.places.(i).initial
   | Some v->if config.bounds="uniform" then Z.min config.bound v else v) in
 let effects=place_effects net in
 let negative=negative_effects ~check net in
 let candidates=ref [] and certificates=ref 0 in
 let covered=Array.make n false and initial=Petri.initial net in
 let invariant_limits=Array.copy constants in
 let certified_sums=if config.bounds="certified" then certified_sums else [] in
 let certify_bound ?(invariant=false) i limit =
   if invariant then invariant_limits.(i)<-Some(match invariant_limits.(i) with None->limit | Some b->Z.min b limit);
   bounds.(i)<-(if known.(i) || config.bounds="uniform" then Z.min bounds.(i) limit else limit);
   known.(i)<-true in
 if config.bounds="certified" then begin
   Option.iter (Array.iteri (certify_bound ~invariant:true)) (Petri.acyclic_bounds ~check net);
   List.iter(fun (id,cap)->match Hashtbl.find_opt place_index id with
     | None->()
     | Some i->
       check();
       if Z.lt cap initial.(i) then
         Status.fail Internal_error "certified bound contradicts the initial marking";
       certify_bound ~invariant:true i cap)certified_bounds;
   (* A bound obtained during the current examination is a marking
      invariant. Account for the places already known to be constant
      before narrowing the remaining counters. *)
   List.iter(fun (sum:Marking_facts.sum)->
     check();
     if not(List.for_all(fun(p,w)->p>=0 && p<n && Z.sign w>0)sum.terms) then
       Status.fail Internal_error "invalid certified marking sum";
     let initial_sum=List.fold_left(fun total(p,w)->Z.add total(Z.mul initial.(p) w))Z.zero sum.terms in
     if Z.gt initial_sum sum.limit || (sum.exact && not(Z.equal initial_sum sum.limit)) then
       Status.fail Internal_error "certified sum contradicts the initial marking";
     let spare=List.fold_left(fun spare(p,w)->match constants.(p) with
       | None->spare|Some v->Z.sub spare(Z.mul v w))sum.limit sum.terms in
     List.iter(fun(p,w)->if Option.is_none constants.(p) then
       certify_bound ~invariant:true p (Z.div spare w))sum.terms)certified_sums
 end;
 let counters=Array.mapi(fun i changes->
   let initial=net.places.(i).initial in
   (* Every firing preserves the initial remainder. A place with only
      nonpositive changes also stays below its initial token count. *)
   if changes<>[] && List.for_all(fun (_,delta)->Z.sign delta<0)changes then
     certify_bound ~invariant:true i initial;
   let step=List.fold_left(fun step (_,delta)->Z.gcd step delta)Z.zero changes |> Z.max Z.one in
   {step;residue=Z.erem initial step}
 )effects in
 let seen=Hashtbl.create 32 in
 let add ids =
   let ids=Array.of_list(List.sort_uniq Int.compare ids) in
   if Array.length ids>1 && not(Hashtbl.mem seen ids) then begin
     Hashtbl.add seen ids ();check();
     let valid,exact=prove effects ids in
     if valid then begin
       incr certificates;
       let total=sum ids (fun i->net.places.(i).initial) in
       Array.iter(fun i->
         certify_bound ~invariant:true i total;
         if Z.leq total Z.one then covered.(i)<-true;
         if Z.equal total Z.zero then constants.(i)<-Some Z.zero)ids;
       candidates:=(ids,total,exact)::!candidates
     end
   end in
 let invariants=structural.invariants in
 let certify_vector vector=
   check();
   let total=Array.fold_left Z.add Z.zero (Array.mapi(fun i c->Z.mul c net.places.(i).initial)vector) in
   Array.iteri(fun i c->if Z.sign c>0 then begin
     certify_bound ~invariant:true i (Z.div total c);
     if Z.sign total=0 then constants.(i)<-Some Z.zero
   end)vector;
   if Array.for_all(fun c->Z.equal c Z.zero || Z.equal c Z.one)vector then
     add(Array.to_list(Array.mapi(fun i c->i,c)vector)|>List.filter_map(fun(i,c)->if Z.equal c Z.one then Some i else None))
   else incr certificates in
 Array.iter certify_vector invariants.nonnegative;
 let reachable_sums ()=List.rev_map(fun (places,total,_)->places,total) !candidates in
 (* Connected incidence components yield conservation laws without elimination. *)
 let parent=Array.init n Fun.id in
 let rec find i=if parent.(i)=i then i else let r=find parent.(i) in parent.(i)<-r;r in
 Array.iter(fun (tr:Petri.transition)->
   match tr.delta with []->() | (i,_)::rest->
     List.iter(fun (j,_)->parent.(find i)<-find j)rest)net.transitions;
 let components=Hashtbl.create n in
 Array.iteri(fun i _->let r=find i in Hashtbl.replace components r (i::Option.value ~default:[] (Hashtbl.find_opt components r)))net.places;
 Hashtbl.to_seq components |> List.of_seq |> List.sort compare |> List.iter(fun (_,ids)->add ids);
 (* Opposite effect columns certify pairwise conserved sums. *)
 let columns=Hashtbl.create n in
 Array.iteri(fun i ds->if ds<>[] then begin
   let opposite=List.map(fun (t,d)->t,Z.neg d)ds in
   match Hashtbl.find_opt columns opposite with
   | Some(j::rest)->add[i;j];Hashtbl.replace columns opposite rest
   | _->Hashtbl.replace columns ds (i::Option.value ~default:[] (Hashtbl.find_opt columns ds))
 end)effects;
 (* Official NUPN annotations are candidates, not trusted safety assertions. *)
 (try List.iter(fun ids->add(Array.to_list ids))(Nupn.groups net)
  with Status.Error(Status.Unsupported,_)->());
 let searched,search_truncated=discover_exclusive ~check ~add ~covered ~initial
   ~eligible:(fun i->constants.(i)=None) ~effects negative in
 if marking_certificates && config.bounds="certified" then
   guarded_exclusive_groups ~check net ~effects ~negative ~initial !candidates
   |> List.sort_uniq compare
   |> List.iter(fun ids->
     if not(List.exists(fun (existing,_,_)->existing=ids)!candidates) then begin
       incr certificates;
       Array.iter(fun i->certify_bound ~invariant:true i Z.one)ids;
       candidates:=(ids,Z.one,false)::!candidates
     end);
 let completed_invariants=if marking_certificates && config.bounds="certified" &&
       not invariants.nonnegative_complete then begin
   let unit_sums=List.filter_map(fun (places,_,exact)->if exact then Some places else None)!candidates in
   (* Inherited or acyclic bounds supply numerical limits, but only
      exact conservation laws cover places for invariant discovery. *)
   let uncovered=Array.map Option.is_none constants in
   Array.iter(fun vector->Array.iteri(fun p w->
     if Z.sign w>0 then uncovered.(p)<-false)vector)invariants.nonnegative;
   List.iter(Array.iter(fun p->uncovered.(p)<-false))unit_sums;
   let vectors=Marking_facts.complete_positive ~limits:invariant_limits
     ~check net ~initial ~basis:invariants.basis
     ~positive:invariants.nonnegative ~unit_sums ~uncovered in
   Array.iter certify_vector vectors;
   vectors
 end else [||] in
 let truncated=ref search_truncated in
 (* Equal place rows preserve equal markings. If their common sum never
    increases, the initial value is a certified individual upper bound. *)
 let aliases=List.map(fun (id,representative)->
   Hashtbl.find place_index id,Hashtbl.find place_index representative
 ) mapping.place_aliases in
 let alias_groups=Hashtbl.create 16 in
 List.iter(fun (member,rep)->
   Hashtbl.replace alias_groups rep (member::Option.value ~default:[rep](Hashtbl.find_opt alias_groups rep))
 ) aliases;
 Hashtbl.iter(fun _ ids->
   let limit=List.fold_left(fun limit i->if not known.(i) then limit else
     Some(match limit with None->bounds.(i) | Some b->Z.min b bounds.(i)))None ids in
   Option.iter(fun b->List.iter(fun i->certify_bound i b)ids)limit
 )alias_groups;
 if config.bounds="certified" && List.mem config.exam ["CTLFireability";"CTLCardinality"]
    && n<=384 && Array.length net.transitions<=100_000/max 1 n then begin
   let open State_equation in
   let goals=Array.to_list(Array.mapi(fun place limit->
     if known.(place) then [] else
       List.map(fun factor->
         let cap=Z.mul (Z.max limit Z.one) (Z.of_int factor) in
         (place,cap),application ">=" [place_name place;number(Z.succ cap)]) [1;2;4])bounds)
     |> List.concat in
   excluded ~check ~timeout:(min 4. (config.timeout*.0.05)) original goals
   |> List.iter(fun (place,cap)->certify_bound ~invariant:true place cap;incr certificates)
 end;
 (* The CTL solver needs a certified domain before it can work backwards
    from individual properties. Try to close a small gap in the bounds. *)
 if config.bounds="certified" && not config.diagnostics &&
    List.mem config.exam ["CTLFireability";"CTLCardinality"] then begin
   let missing=Array.map not known in
   let targets=Array.to_list(Array.mapi(fun place needed->
     if needed then Some place else None)missing) |> List.filter_map Fun.id in
   let count=List.length targets in
   if count>0 && count<=32 then begin
     let exception Targeted_budget in
     let deadline=Unix.gettimeofday()+.min 5. (config.timeout*.0.05) in
     let check_targeted () =
       check();
       if Unix.gettimeofday()>=deadline then raise Targeted_budget in
     let on_group places cap =
       Array.iter(fun place->
         if missing.(place) && (not known.(place) || Z.lt cap bounds.(place)) then begin
           certify_bound ~invariant:true place cap;
           if Z.equal cap Z.zero then constants.(place)<-Some Z.zero;
           incr certificates
         end)places in
     (try ignore(targeted_place_bounds ~workers:config.workers
        ~check:check_targeted ~deadline ~on_group net targets)
      with Targeted_budget->())
   end
 end;
 let repeated_firing_floor=
   if config.bounds<>"certified" || config.seed_repeated_bounds<>Some true then Array.make n false else begin
     let previous=Array.copy bounds in
     Petri.seed_repeated_firing_bounds ~check ~eligible:(fun i->not known.(i)) net initial bounds;
     Array.mapi(fun i bound->Z.gt bound previous.(i))bounds
   end in
 let marking_sums=certified_sums @ (if marking_certificates then
   Marking_facts.sums ~check ~initial ~vectors:(Array.concat [invariants.nonnegative;invariants.basis;completed_invariants])
     (reachable_sums ())
   else []) in
 let disabled_transitions=Array.make (Array.length net.transitions) false in
 let disable ~check ~certified_guards =
   let impossible=Marking_facts.guard_checker ~check ~limits:invariant_limits marking_sums in
   Array.iteri(fun i (tr:Petri.transition)->
     check();
     if not disabled_transitions.(i)
        && (List.exists(fun (p,need)->Option.fold ~none:false
          ~some:(fun tokens->Z.gt need tokens)constants.(p))tr.pre
            || (certified_guards && impossible tr.pre)) then
       disabled_transitions.(i)<-true)net.transitions in
 disable ~check ~certified_guards:false;
 if marking_certificates || certified_sums<>[] then begin
   let exception Expired in
   let deadline=Unix.gettimeofday()+.min 5. (config.timeout*.0.02) in
   let check_probe ()=check();if Unix.gettimeofday()>=deadline then raise Expired in
   (try
      disable ~check:check_probe ~certified_guards:true;
      if n<=384 && Array.length net.transitions<=100_000/max 1 n then begin
        let open State_equation in
        let priority=Array.make n false in
        List.iter(fun p->priority.(p)<-true)guard_seeds;
        let rank pre=List.exists(fun (p,_)->priority.(p))pre,List.length pre in
        let goals=Array.to_list(Array.mapi(fun i (tr:Petri.transition)->
          check_probe();
          if disabled_transitions.(i) || List.length tr.pre<2 || Petri.enabled tr initial
          then None else Some(i,tr.pre))net.transitions)
          |>List.filter_map Fun.id
          |>List.stable_sort(fun (_,a) (_,b)->compare (rank b) (rank a))
          |>List.take 32
          |>List.map(fun (i,pre)->i,application "and"
            (List.map(fun (p,need)->application ">=" [place_name p;number need])pre)) in
        let timeout=min 0.5 (max 0. (deadline-.Unix.gettimeofday())) in
        excluded ~check:check_probe ~timeout original goals
        |>List.iter(fun i->disabled_transitions.(i)<-true)
      end;
      Array.iteri(fun i changes->
        check_probe();
        let initially_empty=Z.equal initial.(i) Z.zero in
        if constants.(i)=None && List.for_all(fun (t,change)->
          disabled_transitions.(t) || (initially_empty && Z.sign change<0))changes then begin
          constants.(i)<-Some initial.(i);
          certify_bound ~invariant:true i initial.(i)
        end)effects;
      disable ~check:check_probe ~certified_guards:true
    with Expired->());
   disable ~check ~certified_guards:false
 end;
 let cost i=width config.encoding (counter_bound counters.(i) bounds.(i)) in
 let options=List.filter_map(fun (ids,total,exact)->
   let removed=Array.fold_left(fun n i->match constants.(i) with None->n | Some v->Z.add n v)Z.zero ids in
   let ids=Array.of_list(Array.to_list ids |> List.filter(fun i->constants.(i)=None)) in
   let total=Z.sub total removed in
   if Array.length ids<2 || not(Z.equal total Z.one) then None else
   let bits=Z.of_int(Z.numbits(Z.of_int(Array.length ids-(if exact then 1 else 0)))) in
   let saving=Z.sub (Array.fold_left(fun n i->Z.add n(cost i))Z.zero ids)bits in
   (* A single equality already removes one counter by elimination.
      Pack exact groups only when the code saves more bits. *)
   if exact && Z.leq saving (Array.fold_left(fun widest i->Z.max widest(cost i))Z.zero ids) then None
   else Some({places=ids;coefficients=Array.make(Array.length ids)Z.one;kind=Exclusive;exact;total},saving)
 )!candidates in
 let options=List.sort(fun (a,sa)(b,sb)->let c=Z.compare sb sa in if c=0 then compare a.places b.places else c)options in
 let used=Array.map Option.is_some constants and groups=ref [] in
 List.iter(fun (g,saving)->if Z.sign saving>0 && Array.for_all(fun i->not used.(i))g.places then
   (groups:=g::!groups;Array.iter(fun i->used.(i)<-true)g.places))options;
 let exact_vectors=Hashtbl.create (Array.length invariants.nonnegative + Array.length invariants.basis) in
 let invariant_vectors=Array.map Petri.Arcs.dense_arcs invariants.nonnegative in
 let basis_vectors=Array.map Petri.Arcs.dense_arcs invariants.basis in
 Array.iter(fun vector->Hashtbl.replace exact_vectors vector ())invariant_vectors;
 Array.iter(fun vector->Hashtbl.replace exact_vectors vector ())basis_vectors;
 let exact_sums=List.filter_map(fun (ids,_,exact)->
   if not exact then None else begin
     let vector=Array.to_list(Array.map(fun i->i,Z.one)ids) in
     if Hashtbl.mem exact_vectors vector then None else Some vector
   end) !candidates in
 let alias_vectors=List.map(fun (i,j)->
   List.sort compare [i,Z.one;j,Z.minus_one])aliases in
 let consumption=Array.make n 0 in
 Array.iter(fun (tr:Petri.transition)->
   List.iter(fun (i,_)->consumption.(i)<-consumption.(i)+1)tr.pre
 )net.transitions;
 let columns=List.init n Fun.id |> List.filter(fun i->not used.(i))
   |> List.sort(fun i j->
     let width=Z.compare(cost j)(cost i) in
     if width<>0 then width else
     let reads=Int.compare consumption.(i) consumption.(j) in
     if reads<>0 then reads else Int.compare i j) in
 let active_effects=Array.map(List.filter(fun (t,_)->not disabled_transitions.(t)))effects in
 let module E=Petri_reduction.Equations in
 let verify pivot equation=E.verify ~initial ~effects:active_effects pivot equation in
 Array.iteri(fun i fixed->Option.iter(fun v->
   if not(verify (Some i) E.{constant=Q.of_bigint v;terms=[]}) then
     Status.fail Internal_error "invalid constant place certificate")fixed)constants;
 (* Signed P-invariants are state equalities too. They need not be
    nonnegative to reconstruct a place from the remaining coordinates, and
    on large nets they are often the only invariants available because the
    nonnegative-cone enumerator is deliberately bounded. *)
 let vectors=Array.of_list(alias_vectors @ exact_sums
   @ Array.to_list basis_vectors @ Array.to_list invariant_vectors) in
 let equations,residual,limited=E.eliminate ~check ~initial ~constants ~columns vectors in
 let equations=if config.auto_strat && config.exam="ReachabilityDeadlock" then
   (* Keep large fan-in guards local. The retained pivot is updated by
      the original events, so the discarded equality stays inductive. *)
   List.filter(fun (place,(equation:E.affine))->
     consumption.(place)=0 || List.length equation.terms<=64)equations
   else equations in
 let equations=if config.bounds="certified" && marking_certificates then begin
   let stored=Array.map Option.is_none constants in
   List.iter(fun (place,_)->stored.(place)<-false)equations;
   let referenced=Array.make n false in
   let mark_inputs (equation:E.affine)=
     List.iter(fun (p,_)->referenced.(p)<-true)equation.terms in
   List.iter(fun (_,equation)->mark_inputs equation)equations;
   List.iter mark_inputs residual;
   let bounded=Array.mapi(fun i bound->known.(i) || Z.leq bound Z.one)bounds in
   let sums=monotone_counter_sums ~check net ~effects ~initial ~stored
     ~pivot:(fun i->not used.(i) && not known.(i) && not referenced.(i)) ~bounded in
   let equations=equations@sums in
   (* The sparse search and the invariant basis can find the same sum.
      Certify its bound in either case so it cannot trigger a restart. *)
   List.iter(fun (place,(equation:E.affine))->
     Option.iter(fun cap->
       if List.for_all(fun (p,_)->known.(p))equation.terms then
         certify_bound ~invariant:true place cap
       else if not known.(place) then
         (* A successor above this bound must also leave at least one of the
            stored fields' bounds. Only the latter needs an overflow guard. *)
         bounds.(place)<-Z.max bounds.(place) cap
     )(unit_sum_cap bounds equation))equations;
   equations
 end else equations in
 if limited then truncated:=true;
 List.iter(fun (i,eq)->
   if not(verify (Some i) eq) then Status.fail Internal_error "invalid place reconstruction";
   used.(i)<-true
 )equations;
 List.iter(fun eq->if not(verify None eq) then Status.fail Internal_error "invalid residual place equation")residual;
 Array.iteri(fun i taken->if not taken then groups:={places=[|i|];coefficients=[|Z.one|];kind=Counter;exact=false;total=bounds.(i)}::!groups)used;
 let groups=Array.of_list(List.sort(fun a b->Int.compare a.places.(0) b.places.(0)) !groups) in
 let after=Array.fold_left(fun acc g->let bits=match g.kind with
   | Counter->cost g.places.(0)
   | Exclusive->Z.of_int(Z.numbits(Z.of_int(Array.length g.places-(if g.exact then 1 else 0)))) in
   Z.add acc (Z.mul (Z.of_int 2)bits))Z.zero groups in
 let initial_floor=Array.init n(fun i->config.bounds<>"uniform" && not known.(i) && Z.gt net.places.(i).initial config.bound) in
 let transition_representative=Array.init(Array.length net.transitions)Fun.id in
 let transition_index=Hashtbl.create(Array.length net.transitions) in
 Array.iteri(fun i (tr:Petri.transition)->Hashtbl.add transition_index tr.id i)net.transitions;
 let transition_aliases=Petri_reduction.Engine.index mapping.transition_aliases in
 Array.iteri(fun i (tr:Petri.transition)->match Hashtbl.find_opt transition_aliases tr.id with
   | None->() | Some representative->transition_representative.(i)<-Hashtbl.find transition_index representative
 )net.transitions;
 if marking_certificates then begin
   let peers=Hashtbl.create 32 in
   let guard=Array.map(fun (tr:Petri.transition)->
     check();List.filter(fun (p,need)->
       not(Option.fold ~none:false ~some:(fun tokens->Z.geq tokens need)constants.(p)))tr.pre
   )net.transitions in
   Array.iteri(fun i (tr:Petri.transition)->
     if not disabled_transitions.(i) && transition_representative.(i)=i then begin
       let same=Option.value ~default:[] (Hashtbl.find_opt peers tr.delta) in
       if List.length same<32 then Hashtbl.replace peers tr.delta (i::same)
     end)net.transitions;
   Array.iteri(fun i (tr:Petri.transition)->
     check();
     if not disabled_transitions.(i) && transition_representative.(i)=i then
       match Hashtbl.find_opt peers tr.delta with
       | None->()
       | Some same->
         Option.iter(fun j->transition_representative.(i)<-j)
           (List.find_opt(fun j->
             (guard.(i)<>guard.(j) || j<i)
             && List.for_all(fun (p,need)->Z.geq (Petri.Arcs.weight p guard.(i)) need)guard.(j)
           )same))net.transitions
 end;
 let invariant_bounds=Array.mapi(fun i bound->
   match constants.(i),invariant_limits.(i) with
   | Some v, _ | None, Some v -> Z.leq v bound
   | None, None -> false)bounds in
 let reachable_sums=List.rev_map(fun (places,total,_)->places,total) !candidates @
   List.filter_map(fun (sum:Marking_facts.sum)->
     if List.for_all(fun(_,w)->Z.equal w Z.one)sum.terms then
       Some(Array.of_list(List.map fst sum.terms),sum.limit)else None)certified_sums in
 {groups;equations;residual;constants;bounds;counters;certified=known;invariant_bounds;initial_floor;reachable_sums;marking_sums;retained_guards=[];repeated_firing_floor;transition_representative;disabled_transitions;
  invariant_rank=Array.length invariants.basis;
  positive_invariant_search_complete=invariants.nonnegative_complete;
  completed_invariants=Array.length completed_invariants;
  before=Z.mul (Z.of_int(2*n)) (let maximum=Array.fold_left Z.max config.bound bounds in if config.encoding="one-hot" then Z.succ maximum else Z.of_int(max 1(Z.numbits maximum)));
  after;tightened=Array.fold_left(fun n b->if Z.lt b config.bound then n+1 else n)0 bounds;certificates= !certificates;searched;truncated= !truncated}
(* Test thresholds requested by the transition compiler, with duplicates
   removed because the compiler shares each comparison for a given place. *)
let guard_thresholds net reduction =
 let thresholds=Array.make(Array.length net.Petri.places)[] in
 let implied=implied_bounds reduction in
 Array.iteri(fun ti (tr:Petri.transition)->if not reduction.disabled_transitions.(ti) then
   let add i limit=if Z.sign limit>=0 && Z.lt limit reduction.bounds.(i) then
     thresholds.(i)<-limit::thresholds.(i) in
   List.iter(fun (i,pre)->add i (Z.pred pre))tr.pre;
   List.iter(fun (i,delta)->if Z.sign delta>0 && not(reduction.invariant_bounds.(i) || implied.(i)) then
     add i (Z.sub reduction.bounds.(i)delta))tr.delta)net.transitions;
 Array.map (List.sort_uniq Z.compare) thresholds

(* Estimate the work of the weighted comparison without allocating ROBDDs.
   Use the same suffix bound and gcd pruning as its compiler, with a small
   fixed work limit so pivot selection cannot recreate the expensive guard. *)
let guard_work_limit=512

let guard_work weights limit =
 let cap=guard_work_limit in
 let count=Array.length weights in
 let sums=Array.make(count+1)Z.zero and gcds=Array.make(count+1)Z.zero in
 for i=count-1 downto 0 do
   sums.(i)<-Z.add weights.(i) sums.(i+1);
   gcds.(i)<-Z.gcd weights.(i) gcds.(i+1)
 done;
 let seen=Hashtbl.create 64 in
 let remaining=ref cap in
 let rec visit i k =
   if !remaining>0 && Z.sign k>=0 && Z.lt k sums.(i) then begin
     let d=gcds.(i) in
     let k=Z.sub k (Z.erem k d) in
     if not(Hashtbl.mem seen (i,k)) then begin
       Hashtbl.add seen (i,k) ();
       decr remaining;
       visit (i+1) k;
       visit (i+1) (Z.sub k weights.(i))
     end
   end in
 visit 0 limit;
 cap- !remaining

let guard_inputs net config reduction =
 let cost i=width config.Config.encoding (counter_bound reduction.counters.(i) reduction.bounds.(i)) in
 let exclusive=Array.make(Array.length net.Petri.places)false in
 Array.iter(fun g->if g.kind=Exclusive then Array.iter(fun i->exclusive.(i)<-true)g.places)reduction.groups;
 cost,exclusive

let guard_cost ~check ~thresholds net config reduction =
 let module E=Petri_reduction.Equations in
 let cost,exclusive=guard_inputs net config reduction in
 fun i (equation:E.affine) ->
   if thresholds.(i)=[] then 0,0 else begin
     check();
     let constant,terms,denominator=E.numerator equation in
     let value=
       if List.exists(fun (j,_)->Z.gt (cost j) (Z.of_int 256))terms then
         guard_work_limit,guard_work_limit*List.length thresholds.(i)
       else
         let offset=ref constant and weights=ref [] in
         let add weight=
           if Z.sign weight<0 then offset:=Z.add !offset weight;
           if not(Z.equal weight Z.zero) then weights:=Z.abs weight::!weights in
         List.iter(fun (j,coefficient)->
           if exclusive.(j) then add coefficient
           else begin
             let counter=reduction.counters.(j) in
             offset:=Z.add !offset (Z.mul coefficient counter.residue);
             let scale=Z.mul coefficient counter.step in
             for bit=Z.to_int(cost j)-1 downto 0 do
               add(if config.encoding="one-hot" then Z.mul scale (Z.of_int bit)
                   else Z.shift_left scale bit)
             done
           end)(List.rev terms);
         let weights=Array.of_list(List.rev !weights) in
         List.fold_left(fun (worst,total) threshold->
           let work=guard_work weights (Z.sub (Z.mul threshold denominator) !offset) in
           max worst work,total+work)(0,0)thresholds.(i) in
     value
   end

let guard_estimator ~check ~thresholds net config reduction =
 let calculate=guard_cost ~check ~thresholds net config reduction in
 let estimates=Hashtbl.create 64 in
 fun i equation->
   match Hashtbl.find_opt estimates (i,equation) with
   | Some value->value
   | None->let value=calculate i equation in Hashtbl.add estimates (i,equation) value;value

let dense_domain_equation (equation:Petri_reduction.Equations.affine) =
 List.length equation.terms>=32

let retain_guard_places ~check ~accept net config reduction =
 let thresholds=guard_thresholds net reduction in
 let implied=implied_bounds reduction in
 let estimate=guard_estimator ~check ~thresholds net config reduction in
 let uses=Array.make (Array.length net.Petri.places) 0 in
 Array.iteri(fun i (event:Petri.transition)->
   check();
   if not reduction.disabled_transitions.(i) then
     List.iter(fun (p,_)->uses.(p)<-uses.(p)+1)event.pre)net.transitions;
 let bits place=
   width config.Config.encoding (counter_bound reduction.counters.(place) reduction.bounds.(place)) in
 let candidates=List.filter_map(fun (place,(equation:Petri_reduction.Equations.affine))->
   check();
   let terms=List.length equation.terms in
   let domain=List.mem config.Config.exam ["LTLCardinality";"LTLFireability"] && dense_domain_equation equation in
   let work,_=if terms<8 then 0,0 else estimate place equation in
   let zero_test=(reduction.invariant_bounds.(place) || implied.(place)) &&
     thresholds.(place)=[Z.zero] && Q.sign equation.constant=0 &&
     List.for_all(fun (_,weight)->Q.sign weight>0)equation.terms in
   if domain || not zero_test && ((uses.(place)>0 && terms>=48) || work>=guard_work_limit) then
     let benefit=Int64.mul (Int64.of_int(max work terms)) (Int64.of_int(max 1 uses.(place))) in
     let cost=Z.to_int (Z.min (Z.of_int 256) (Z.max Z.one (bits place))) in
     Some(terms>=64 && uses.(place)>=64,Int64.div benefit (Int64.of_int cost),work,terms,place)
   else None)
   reduction.equations |> List.sort (fun a b->compare b a) |> List.take 32 in
 let retained=ref 0 in
 List.fold_left(fun reduction (critical,_,_,_,place)->
   check();
   if !retained>=8 then reduction else
   let bound=reduction.bounds.(place) in
   let group={places=[|place|];coefficients=[|Z.one|];kind=Counter;exact=false;total=bound} in
   let bits=bits place in
   let candidate={reduction with
     groups=Array.append reduction.groups [|group|];
     equations=List.remove_assoc place reduction.equations;
     retained_guards=place::reduction.retained_guards;
     after=Z.add reduction.after (Z.mul (Z.of_int 2) bits)} in
   if accept ~critical candidate then (incr retained;candidate) else reduction)
   reduction candidates

let optimize_guards ~check ~accept ~thresholds net config reduction =
 let module E=Petri_reduction.Equations in
 let calculate=guard_cost ~check ~thresholds net config reduction in
 let cost,exclusive=guard_inputs net config reduction in
 let equations=Array.of_list reduction.equations in
 let workers=config.Config.workers in
 let estimates=Mcc_domains.init ~workers (Array.length equations) (fun index->
   let i,equation=equations.(index) in calculate i equation) in
 let baseline_estimates=Hashtbl.create (Array.length equations) in
 Array.iteri(fun index equation->Hashtbl.replace baseline_estimates equation estimates.(index))equations;
 let estimate i equation=match Hashtbl.find_opt baseline_estimates (i,equation) with
   | Some value->value
   | None->calculate i equation in
 let accumulate (worst,total) (w,t)=max worst w,total+t in
 let score equations=List.fold_left(fun previous (i,e)->accumulate previous (estimate i e))
   (0,0)equations in
 let baseline=Array.fold_left accumulate (0,0) estimates in
 if fst baseline<64 then reduction else begin
   let candidates=List.stable_sort(fun (i,a) (j,b)->compare (estimate j b) (estimate i a))reduction.equations in
   let candidates=List.to_seq candidates |> Seq.concat_map(fun (keep,(equation:E.affine))->
     if fst(estimate keep equation)<64 then Seq.empty else
     List.to_seq equation.terms |> Seq.filter_map(fun (remove,_)->
       if not exclusive.(remove) && Z.equal (cost keep) (cost remove)
       then Some(keep,remove) else None)) |> Seq.take 24 |> Array.of_seq in
   (* A candidate always starts from the original equations. Only scoring
      uses the frozen cache. The caller accepts improvements in the old order. *)
   let best=ref reduction and best_score=ref baseline in
   let consider (keep,remove,equations,residual,quality) =
     if quality < !best_score then begin
       let groups=Array.map(fun g->
         if g.kind=Counter && g.places.(0)=remove then {g with places=[|keep|];total=reduction.bounds.(keep)}
         else g)reduction.groups in
       Array.sort(fun a b->Int.compare a.places.(0) b.places.(0))groups;
       let candidate={reduction with groups;equations;residual} in
       if accept candidate then begin best:=candidate;best_score:=quality end
     end in
   let jobs=Array.length candidates in
   let lanes=Mcc_domains.count ~workers ~jobs in
   let rec run first =
     if first<jobs then begin
       let count=min lanes (jobs-first) in
       let trials=Mcc_domains.init ~workers:lanes count (fun offset->
         check();
         let keep,remove=candidates.(first+offset) in
         let equations,residual=E.exchange ~keep ~remove reduction.equations reduction.residual in
         keep,remove,equations,residual,score equations) in
       Array.iter consider trials;
       run (first+count)
     end in
   run 0;
   if !best!=reduction then begin
     let initial=Petri.initial net in
     let effects=place_effects net |> Array.map(List.filter(fun (t,_)->not reduction.disabled_transitions.(t))) in
     let verify pivot equation=if not(E.verify ~initial ~effects pivot equation) then
       Status.fail Internal_error "invalid guard-aware pivot exchange" in
     List.iter(fun (i,e)->verify (Some i) e)(!best).equations;
     List.iter(verify None)(!best).residual
   end;
   !best
 end

let to_json ?required ?(capacity=65_536) net r =
 let required=Option.value ~default:r.after required in
 let place i=`String net.Petri.places.(i).id in
 let expression (eq:Petri_reduction.Equations.affine)=
   ["constant",`String(Q.to_string eq.constant);
    "terms",`List(List.map(fun(i,c)->`Assoc["place",place i;"coefficient",`String(Q.to_string c)])eq.terms)] in
 let ids g=`List(Array.to_list(Array.map(fun i->`String net.Petri.places.(i).id)g.places)) in
 `Assoc["variables_before",`String(Z.to_string r.before);"variables_after",`String(Z.to_string required);
 "paired_variables_after",`String(Z.to_string r.after);
 "admissible",`Bool(Z.leq required (Z.of_int capacity));
 "initial_within_bounds",`Bool(Array.for_all Fun.id(Array.mapi(fun i (p:Petri.place)->Z.leq p.initial r.bounds.(i))net.Petri.places));
 "constant_places",`Int(Array.fold_left(fun n v->if v=None then n else n+1)0 r.constants);
 "tightened_bounds",`Int r.tightened;
 "certified_place_bounds",`Int(Array.fold_left(fun n b->if b then n+1 else n)0 r.certified);
 "initial_floor_places",`Int(Array.fold_left(fun n b->if b then n+1 else n)0 r.initial_floor);
 "repeated_firing_floor_places",`Int(Array.fold_left(fun n b->if b then n+1 else n)0 r.repeated_firing_floor);
 "certificates",`Int r.certificates;"discovery_seeds",`Int r.searched;"discovery_truncated",`Bool r.truncated;
 "positive_marking_sums",`Int(List.length r.marking_sums);
 "completed_invariants",`Int r.completed_invariants;
 "retained_guard_places",`List(List.rev_map place r.retained_guards);
 "disabled_transitions",`Int(Array.fold_left(fun n disabled->if disabled then n+1 else n)0 r.disabled_transitions);
 "p_invariant_rank",`Int r.invariant_rank;"positive_p_invariant_search_complete",`Bool r.positive_invariant_search_complete;
 "bounds",`List(Array.to_list(Array.mapi(fun i b->
   `Assoc["place",place i;"bound",`String(Z.to_string b);"certificate",`Bool r.certified.(i);
          "initial_floor",`Bool r.initial_floor.(i);"repeated_firing_floor",`Bool r.repeated_firing_floor.(i);
          "step",`String(Z.to_string r.counters.(i).step);
          "residue",`String(Z.to_string r.counters.(i).residue)])r.bounds));
 "reconstructions",`List(List.map(fun(i,eq)->`Assoc(("place",place i)::expression eq))r.equations);
 "residual_equations",`List(List.map(fun eq->`Assoc(expression eq))r.residual);
 "groups",`List(Array.to_list(Array.map(fun g->`Assoc["places",ids g;
   "coefficients",`List(Array.to_list(Array.map(fun n->`String(Z.to_string n))g.coefficients));
   "kind",`String(match g.kind with Counter->"counter"|Exclusive->"exclusive");
   "exact",`Bool g.exact;"total",`String(Z.to_string g.total)])r.groups));
 "duplicate_transitions_removed",`Int(Array.length r.transition_representative-
   (Array.to_list r.transition_representative |> List.sort_uniq Int.compare |> List.length))]
