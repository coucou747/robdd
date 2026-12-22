(* A phase fixes a collection of irreversible Boolean places. A certified
   symmetric family is represented by a prefix of progressed members. The
   stabilizer of that prefix maps every possible crossing to a canonical
   crossing, so no permutation of an encoded state or loss of correlations
   is necessary. *)
type marker = { place:int; initial:bool; changes:int list; readers:int }
type key = int * int

type plan = {
  net:Petri.t;
  reduction:Reduction.t;
  family:marker array;
  roles:Symmetry.family option;
  swaps:int array array;
  singles:marker array;
  controls:marker array;
  moves:int list array;
  derived:(int * int * int list) list;
  needs:int list array;
  sums:Marking_facts.sum list;
  stride:int;
}

exception Reject of string

let diagnostics plan =
  let names markers=Array.to_list(Array.map(fun marker->
    `String plan.net.places.(marker.place).id)markers) in
  ["symmetric_markers",`List(names plan.family);
   "individual_markers",`List(names plan.singles);
   "max_phases",`Int((Array.length plan.family+1)*plan.stride);
   "derived_controls",`Int(List.length plan.derived);
   "conditional_zero_places",`Int(Array.fold_left(fun n needs->if needs=[] then n else n+1)0 plan.needs)]

let monotone_markers ~check ?(on_sum=ignore) (net:Petri.t) reduction =
  let n=Array.length net.places in
  let changes=Array.make n [] and readers=Array.make n 0 and degree=Array.make n 0
  and valid=Array.make n true in
  let initial=Petri.initial net in
  Array.iteri(fun ti (tr:Petri.transition)->
    check();
    List.iter(fun (p,d)->
      let expected=if Z.equal initial.(p) Z.zero then Z.one else Z.minus_one in
      if not(Z.equal d expected) then valid.(p)<-false;
      changes.(p)<-ti::changes.(p))tr.delta;
    List.iter(fun(p,_)->readers.(p)<-readers.(p)+1;degree.(p)<-degree.(p)+1)tr.pre;
    List.iter(fun(p,_)->degree.(p)<-degree.(p)+1)tr.post)net.transitions;
  Array.init n(fun place->
    if not valid.(place) || changes.(place)=[] || Z.gt initial.(place) Z.one ||
       Z.equal (Reduction.bounds reduction).(place) Z.zero then None else
    let one_safe=(Reduction.invariant_bounds reduction).(place) && Z.equal (Reduction.bounds reduction).(place) Z.one ||
      match Marking_facts.nonincreasing_unit_sum ~check ~tie_break:(Array.get degree) net place with
      | Some sum when Z.equal sum.limit Z.one->on_sum sum;true
      | _->false in
    if one_safe then Some {place;initial=Z.equal initial.(place) Z.one;changes=changes.(place);readers=readers.(place)}
    else None)

let choose_family ~check net candidates families =
  (* Coupled symmetries include places outside the named process roles.
     Recover the already verified full swaps to identify which additional
     controls really are fixed by the symmetric group. *)
  let coupled=if List.exists(fun family->not family.Symmetry.local)families then
      Symmetry.detect_coupled_swaps ~check net else [] in
  let local=List.filter(fun family->family.Symmetry.local)families
    |> Symmetry.verify_population_families ~check net
    |> List.map(fun family->
      let swaps=Array.to_list(Array.sub family.Symmetry.members 1 (Array.length family.Symmetry.members-1))
        |> List.map(fun member->
          let map=Array.init(Array.length net.Petri.places) Fun.id in
          Array.iter2(fun a b->map.(a)<-b;map.(b)<-a)family.Symmetry.members.(0)member;map) in
      family,swaps) in
  let best=ref ([||],[],None,0) in
  List.iter(fun (family,swaps)->
    let size=Array.length family.Symmetry.members in
    if size>=2 && List.length swaps=size-1 then
      Array.iter(fun p->
        check();
        match candidates.(p) with
        | None->()
        | Some marker->
          let members=Array.of_list(p::List.map(fun map->map.(p))swaps) in
          if Array.length(Array.of_list(List.sort_uniq Int.compare(Array.to_list members)))=size &&
             Array.for_all(fun p->match candidates.(p) with Some m->m.initial=marker.initial|None->false)members &&
             List.for_all(fun (index,map)->Array.for_all Fun.id (Array.mapi(fun i p->
               map.(p)=members.(if i=0 then index else if i=index then 0 else i))members))
               (List.mapi(fun i map->i+1,map)swaps) then begin
            let markers=Array.map(fun p->Option.get candidates.(p))members in
            let score=Array.fold_left(fun sum m->sum+m.readers)0 markers in
            let _,_,_,previous= !best in
            if score>previous then best:=(markers,swaps,Some family,score)
          end)family.Symmetry.members.(0)) (coupled@local);
  let family,swaps,roles,_= !best in family,swaps,roles

(* Detect affine controls with changes equal to a sum of the selected
   progress bits (or its negative). The identity is tested on every
   transition, including ones unrelated to the selected markers. *)
let derived_controls ~check (net:Petri.t) controls =
  let changes=Array.make(Array.length net.places)[] in
  Array.iteri(fun ti (tr:Petri.transition)->check();List.iter(fun(p,d)->changes.(p)<-(ti,d)::changes.(p))tr.delta)net.transitions;
  Array.to_list(Array.mapi(fun p changes->
    check();
    match changes with []->None | (_,delta)::_ when Z.equal (Z.abs delta) Z.one->
      let sign=Z.sign delta in
      if List.exists(fun(_,d)->not(Z.equal d delta))changes then None else
      let support=Hashtbl.create(List.length changes) in
      List.iter(fun(ti,_)->Hashtbl.add support ti ())changes;
      let terms=Array.to_list(Array.mapi(fun i marker->
        if List.for_all(Hashtbl.mem support)marker.changes then Some i else None)controls)
        |> List.filter_map Fun.id in
      let seen=Hashtbl.create(List.length changes) in
      let disjoint=List.for_all(fun i->List.for_all(fun ti->
        if Hashtbl.mem seen ti then false else (Hashtbl.add seen ti ();true))controls.(i).changes)terms in
      if disjoint && Hashtbl.length seen=Hashtbl.length support then Some(p,sign,terms)else None
    | _->None)changes) |> List.filter_map Fun.id

(* A place initially empty can only be marked after an irreversible
   positive guard common to every one of its producers. *)
let required_markers ~check (net:Petri.t) controls =
  let index=Array.make(Array.length net.places)(-1) in
  Array.iteri(fun i marker->if not marker.initial then index.(marker.place)<-i)controls;
  let needs=Array.make(Array.length net.places)None in
  Array.iter(fun (tr:Petri.transition)->
    check();
    let required=List.filter_map(fun(p,_)->if index.(p)>=0 then Some index.(p)else None)tr.pre @
      List.filter_map(fun(p,d)->if index.(p)>=0 && Z.sign d>0 then Some index.(p)else None)tr.delta
      |> List.sort_uniq Int.compare in
    List.iter(fun(p,d)->if Z.sign d>0 && Z.equal net.places.(p).initial Z.zero then
      needs.(p)<-Some(match needs.(p) with None->required|Some previous->List.filter(fun i->List.mem i required)previous))tr.delta)net.transitions;
  Array.map(Option.value ~default:[])needs

let total_sum net limit=Marking_facts.{
  terms=List.init(Array.length net.Petri.places)(fun p->p,Z.one);limit;exact=false}

let add_total_sum net limit sums =
  let sum=total_sum net limit in
  if List.mem sum sums then sums else sum::sums

let prepare ~check ~families ?sum_cap (net:Petri.t) (config:Config.t) global =
  match global with
  | Symbolic.Legacy _->None
  | Symbolic.Reduced(reduction,_,_) when config.multispace<>"off" && config.exam="StateSpace" &&
      config.encoding="binary" && Config.local_relation config && Array.for_all Fun.id (Reduction.invariant_bounds reduction)->
    let additional_sums=ref [] in
    let candidates=monotone_markers ~check ~on_sum:(fun sum->additional_sums:=sum::!additional_sums) net reduction in
    let family,swaps,roles=choose_family ~check net candidates families in
    let size=Array.length family in
    let selected=Array.to_list family in
    let maximum=1024 in
    let rec capacity n phases=if phases*2>maximum || n=6 then n else capacity(n+1)(phases*2) in
    let limit=capacity 0 (size+1) in
    let singles=Array.to_list candidates |> List.filter_map Fun.id
      |> List.filter(fun marker->not(List.exists(fun m->m.place=marker.place)selected) &&
          List.for_all(fun map->map.(marker.place)=marker.place)swaps)
      |> List.sort(fun a b->compare (b.readers,b.place)(a.readers,a.place)) in
    let rec select remaining chosen = function
      | _ when remaining=0->List.rev chosen
      | []->List.rev chosen
      | marker::rest when List.exists(fun m->m.changes=marker.changes)(selected@chosen)->select remaining chosen rest
      | marker::rest->select(remaining-1)(marker::chosen)rest in
    let singles=Array.of_list(select limit [] singles) in
    if (size+1)*(1 lsl Array.length singles)>maximum || size+Array.length singles<2 ||
       (config.multispace<>"force" && (Z.lt(Symbolic.required_variables global)(Z.of_int 64) ||
          (size<4 && Array.length singles<3))) then None else
    let controls=Array.append family singles in
    let moves=Array.make(Array.length net.transitions)[] in
    Array.iteri(fun i marker->List.iter(fun ti->moves.(ti)<-i::moves.(ti))marker.changes)controls;
    let moves=Array.map(List.sort Int.compare)moves in
    let sums=Array.to_list(Reduction.groups reduction) |> List.filter_map(fun (g:Reduction.group)->
      if g.kind=Reduction.Exclusive then Some Marking_facts.{terms=Array.to_list(Array.map(fun p->p,Z.one)g.places);limit=Z.one;exact=g.exact}
      else None) in
    let sums=List.filter(fun (sum:Marking_facts.sum)->List.for_all(fun(_,w)->Z.sign w>0)sum.terms)
      (sums @ !additional_sums @ Reduction.marking_sums reduction) in
    let sums=Option.fold ~none:sums ~some:(fun limit->add_total_sum net limit sums)sum_cap in
    Some {net;reduction;family;roles;swaps=Array.of_list swaps;singles;controls;moves;derived=derived_controls ~check net controls;
      needs=required_markers ~check net controls;sums;stride=1 lsl Array.length singles}
  | _->None

let progressed plan (count,mask) i =
  let size=Array.length plan.family in
  if i<size then i<count else mask land (1 lsl (i-size))<>0

let fixed_values ~check plan key =
  let values=Array.copy(Reduction.constants plan.reduction) in
  let set p value=match values.(p) with
    | Some previous when not(Z.equal previous value)->raise(Reject "inconsistent_phase_constants")
    | Some _->false
    | None->values.(p)<-Some value;true in
  Array.iteri(fun p bound->if Z.equal bound Z.zero then ignore(set p Z.zero))(Reduction.bounds plan.reduction);
  Array.iteri(fun i marker->ignore(set marker.place (if marker.initial<>progressed plan key i then Z.one else Z.zero)))plan.controls;
  List.iter(fun(p,sign,terms)->
    let count=List.fold_left(fun count i->if progressed plan key i then count+1 else count)0 terms in
    ignore(set p (Z.add plan.net.places.(p).initial (Z.of_int(sign*count)))))plan.derived;
  Array.iteri(fun p requirements->if List.exists(fun i->not(progressed plan key i))requirements then ignore(set p Z.zero))plan.needs;
  let rec propagate () =
    let changed=ref false in
    List.iter(fun (sum:Marking_facts.sum)->
      check();
      let known,unknown=List.fold_left(fun(known,unknown)(p,w)->match values.(p) with
        | Some v->Z.add known (Z.mul v w),unknown|None->known,(p,w)::unknown)(Z.zero,[])sum.terms in
      if Z.gt known sum.limit then raise(Reject "inconsistent_phase_sum");
      let update p value=if set p value then changed:=true in
      if Z.equal known sum.limit then List.iter(fun(p,_)->update p Z.zero)unknown
      else match unknown with
        | [p,w] when sum.exact->let value,remainder=Z.ediv_rem (Z.sub sum.limit known) w in
          if not(Z.equal remainder Z.zero) then raise(Reject "inconsistent_phase_sum");update p value
        | _->())plan.sums;
    if !changed then propagate () in
  propagate ();values

type edge = Internal | Crossing of key | Noncanonical | Impossible
let edge plan ((count,mask) as key) ti =
  let size=Array.length plan.family in
  let moves=plan.moves.(ti) in
  if moves=[] then Internal else if List.exists(progressed plan key)moves then Impossible else
  let family,singles=List.partition(fun i->i<size)moves in
  if family<>List.init(List.length family)(fun i->count+i) then Noncanonical else
  Crossing(count+List.length family,List.fold_left(fun mask i->mask lor (1 lsl (i-size)))mask singles)

let possible values may (tr:Petri.transition) =
  List.for_all(fun(p,w)->may.(p) && Option.fold ~none:true ~some:(Z.leq w)values.(p))tr.pre

let choose n k =
  let rec loop i value=if i>k then value else loop(i+1)(Z.divexact(Z.mul value(Z.of_int(n-i+1)))(Z.of_int i)) in
  loop 1 Z.one

(* A cycle and a transposition generate all permutations of a block.
   The stabilizer of a phase consists of the two independent blocks of
   progressed and unprogressed members. Guard orbits under that stabilizer
   have identical numbers of enabled markings. *)
let stabilizer_generators ~check plan count =
  let compose a b=Array.map(fun p->a.(p))b in
  let star i=plan.swaps.(i-1) in
  let swap i j=if i=0 then star j else compose (star i) (compose (star j) (star i)) in
  let block first size =
    if size<2 then [] else
    let first_swap=swap first (first+1) in
    if size=2 then [first_swap] else begin
      let cycle=ref first_swap in
      for i=first+2 to first+size-1 do
        check();cycle:=compose (swap first i) !cycle
      done;
      [first_swap;!cycle]
    end in
  block 0 count @ block count (Array.length plan.family-count)

let guard_orbits ~check generators counts =
  if generators=[] then Hashtbl.to_seq counts |>List.of_seq else
  let seen=Hashtbl.create(Hashtbl.length counts) in
  Hashtbl.fold(fun guard _ orbits->
    check();
    if Hashtbl.mem seen guard then orbits else begin
      let pending=Queue.create() and multiplicity=ref 0 in
      let visit guard=
        if not(Hashtbl.mem seen guard) then
          match Hashtbl.find_opt counts guard with
          | None->()
          | Some n->Hashtbl.add seen guard ();Queue.add guard pending;
            multiplicity:= !multiplicity+n in
      visit guard;
      while not(Queue.is_empty pending) do
        check();
        let current=Queue.take pending in
        List.iter(fun map->visit(List.map(fun(p,w)->map.(p),w)current |>List.sort compare))generators
      done;
      (guard,!multiplicity)::orbits
    end)counts []

(* A common process-contiguous frame keeps the transfer between phases
   order preserving. Group codes are kept together as well: globally
   interleaving their bits destroys the locality exposed by fixed controls. *)
let phase_order plan global =
  match global,plan.roles with
  | Symbolic.Reduced(reduction,layout,timings),Some family when Option.is_none layout.reservation->
    let rank=Symmetry_order.ranks (Array.length plan.net.places)[family] in
    let priorities=Array.map(fun g->Array.fold_left(fun priority p->min priority rank.(p))max_int g.Reduction.places)
      (Reduction.groups reduction) in
    let groups=Array.init(Array.length priorities)Fun.id in
    Array.stable_sort(fun a b->Int.compare priorities.(a) priorities.(b))groups;
    let positions=Array.to_list groups |>List.concat_map(fun group->
      List.init(Z.to_int layout.widths.(group))(fun bit->group,bit)) in
    Symbolic.Reduced(reduction,{layout with positions=Some positions;ordering=None},timings)
  | _->global

let active_bits ~check ?upper reduction fields values =
  Array.to_list(Array.mapi(fun i (group:Reduction.group)->
    check();
    let bits=fields.(i) in
    let codes=match group.kind with
      | Reduction.Counter->
        let p=group.places.(0) in
        Option.map(fun v->[Reduction.counter_value (Reduction.counters reduction).(p) v])values.(p)
      | Reduction.Exclusive->
        let offset=if group.exact then 0 else 1 in
        let positive=Array.find_index(fun p->Option.fold ~none:false ~some:(fun v->Z.sign v>0)values.(p))group.places in
        Some(match positive with Some i->[Z.of_int(i+offset)]|None->
          let allowed=Array.to_list(Array.mapi(fun i p->match values.(p) with
            | Some v when Z.equal v Z.zero->None|_->Some(Z.of_int(i+offset)))group.places) |>List.filter_map Fun.id in
          if group.exact then allowed else Z.zero::allowed) in
    match codes with
    | None->
      (match upper with None->[] | Some bounds->
        let p=group.places.(0) in
        let width=Z.numbits(Reduction.counter_bound (Reduction.counters reduction).(p) bounds.(p)) in
        Array.to_list(Array.mapi(fun bit variable->if bit>=width then Some(variable,false)else None)bits)
        |>List.filter_map Fun.id)
    | Some []->raise(Reject "empty_phase_field") | Some (first::rest)->
      Array.to_list(Array.mapi(fun bit variable->let value=Z.testbit first bit in
        if List.for_all(fun code->Z.testbit code bit=value)rest then Some(variable,value)else None)bits)
      |>List.filter_map Fun.id)(Reduction.groups reduction)) |> List.concat

module type Bdd = sig
  include Robdds.Intf.S with type var=int
  val restrict_constants : (int * bool) list -> t -> t
  val and_exists_many : VarsSet.t -> t -> t array -> t array
  val and_exists_assign : VarsSet.t -> t -> t -> t -> t
  val and_exists_assign_except : VarsSet.t -> t -> t -> t -> t -> t
  val intersects : t -> t -> bool
  val with_operation_check : check:(unit -> unit) -> (unit -> 'a) -> 'a
end

type result = { states:Z.t; transitions:Z.t; max_tokens:Z.t; max_place:Z.t;
                phases:int; peak_bits:int; peak_internal:int }

module Make(B:Bdd) = struct
  module S=Symbolic.Make(B)
  module P=Property.Make(B)
  open B

  type frame = { values:Z.t option array; fixed:(int*bool) list }
  type entry = {
    mutable seed:B.t;
    mutable quotients:(key * S.phase_transfer) list;
    may:bool array;
  }

  (* Reprove bounds on the restricted transition set. A nonincreasing unit
     sum is useful only if all actual incoming markings satisfy its bound.
     Checking the seed retains correlations between the phase entries. *)
  let phase_bounds ~check ~deadline ?max_place plan model static known internal seed =
    let bounds=Array.copy(Reduction.bounds plan.reduction) in
    Option.iter(fun cap->Array.iteri(fun p upper->bounds.(p)<-Z.min upper cap)bounds)max_place;
    (* Consume the fixed part of every already certified positive sum.
       This also uses an exact total-token maximum learned by another
       examination or by the preliminary StateSpace proofs. *)
    List.iter(fun (sum:Marking_facts.sum)->
      check();
      let spare=List.fold_left(fun spare(p,w)->match known.(p) with
        | Some v->Z.sub spare (Z.mul v w)|None->spare)sum.limit sum.terms in
      if Z.sign spare<0 then raise(Reject "inconsistent_phase_bound");
      List.iter(fun(p,w)->if Option.is_none known.(p) then bounds.(p)<-Z.min bounds.(p)(Z.div spare w))sum.terms)plan.sums;
    let targets=Array.to_list(Reduction.groups plan.reduction) |>List.filter_map(fun group->
      let p=group.Reduction.places.(0) in
      if group.kind=Reduction.Counter && Option.is_none known.(p) && Z.gt bounds.(p) Z.one
      then Some p else None) in
    if targets=[] then bounds else
    let transitions=Array.to_list(Array.mapi(fun i tr->if internal.(i) then Some tr else None)plan.net.transitions)
      |>List.filter_map Fun.id |>Array.of_list in
    (* The search for a unit bound uses an initial marking to guide its
       choices. Use a genuine phase entry, then verify every entry below. *)
    let static_bits=VarsMap.from_list static.fixed in
    let variables=List.filter(fun v->not(VarsMap.mem v static_bits))(S.Model.vars model) in
    let exception Entry of (int * bool) list in
    let assignment=try iter(fun binding->raise(Entry binding))variables seed;
      raise(Reject "empty_bound_seed") with Entry binding->VarsMap.from_list(binding@static.fixed) in
    let marking=S.Model.decode model (fun v->VarsMap.find v assignment) in
    let places=Array.mapi(fun p place->{place with Petri.initial=marking.(p)})plan.net.places in
    let phase_net={plan.net with Petri.places;transitions} in
    let restrict=restrict_constants static.fixed in
    let at_least p value=match known.(p) with
      | Some tokens->if Z.geq tokens value then t else f
      | None->restrict(not'(S.Arithmetic.bits_le (S.Model.token_bits model p) (Z.pred value))) in
    let seed_one_safe members =
      let seen=ref f in
      Array.for_all(fun p->
        check();
        let positive=at_least p Z.one in
        let safe=not(intersects seed (at_least p (Z.of_int 2))) &&
          not(intersects seed (positive &&& !seen)) in
        if safe then seen:= !seen ||| positive;
        safe)members in
    let groups=ref [] in
    ignore(Reduction.targeted_place_bounds ~check ~deadline phase_net targets
      ~on_group:(fun members _->groups:=members::!groups));
    List.iter(fun members->
      if Array.exists(fun p->Z.gt bounds.(p) Z.one && Option.is_none known.(p))members &&
         seed_one_safe members then
        Array.iter(fun p->bounds.(p)<-Z.min bounds.(p) Z.one)members)!groups;
    bounds

  (* Recompute signed invariants on the internal incidence matrix. A free
     write-only counter column yields a candidate affine reconstruction
     from the pivot columns. Verify the constant on the complete entry
     set, rather than assuming that a sampled entry defines the phase. *)
  let phase_affine ~check ~deadline plan local known bounds internal =
    let module I=Petri_reduction.Invariants in
    let module Row=I.Sparse_row in
    let n=Array.length plan.net.places in
    let read=Array.make n false and produced=Array.make n false in
    Array.iteri(fun i (tr:Petri.transition)->
      check();
      if internal.(i) then begin
        List.iter(fun(p,_)->read.(p)<-true)tr.pre;
        List.iter(fun(p,d)->if Z.sign d>0 then produced.(p)<-true)tr.delta
      end)plan.net.transitions;
    (* An eliminated encoded counter must not be used by another
       reconstructed place (which could appear in an internal guard). *)
    let referenced=Array.make n false in
    List.iter(fun(_,equation: int * Petri_reduction.Equations.affine)->
      List.iter(fun(p,_)->referenced.(p)<-true)equation.terms)(Reduction.equations plan.reduction);
    let active=VarsSet.from_list(S.Model.vars local) in
    let field p=Array.to_list(S.Model.current_bits(S.Model.fields local).(p)) |>List.filter(fun v->VarsSet.mem v active) in
    let targets=Array.to_list(Reduction.groups plan.reduction) |>List.filter_map(fun group->
      let p=group.Reduction.places.(0) in
      if group.kind=Reduction.Counter && Option.is_none known.(p) && produced.(p) &&
         not read.(p) && not referenced.(p) && field p<>[] then Some p else None) in
    let targets=List.stable_sort(fun a b->Int.compare(List.length(field a))(List.length(field b)))targets in
    if targets=[] then [],t else
    let exception Affine_budget in
    let check_local ()=check();if Unix.gettimeofday()>=deadline then raise Affine_budget in
    let dropped=ref [] and reconstruction=ref t in
    (try B.with_operation_check ~check:check_local (fun()->
      let other=List.init n Fun.id |>List.filter(fun p->Option.is_none known.(p) && not(List.mem p targets)) in
      let columns=Array.of_list(other@targets) in
      let index=Array.make n (-1) in
      Array.iteri(fun i p->index.(p)<-i)columns;
      let rows=Array.to_list(Array.mapi(fun i (tr:Petri.transition)->
        if not internal.(i) then None else
        Some(List.filter_map(fun(p,d)->if index.(p)<0 then None else Some(index.(p),d))tr.delta))
        plan.net.transitions) |>List.filter_map Fun.id in
      let pivots,pivot_columns=I.sparse_row_basis ~check:check_local (Array.length columns)rows in
      let descending=List.sort (fun a b->Int.compare b a)pivot_columns in
      let exception Entry of (int*bool) list in
      let seed=S.Model.initial local in
      let marking=try iter(fun binding->raise(Entry binding))(S.Model.vars local)seed;
        raise(Reject "empty_affine_seed") with Entry binding->
        let assignment=VarsMap.from_list binding in S.Model.decode local(fun v->VarsMap.find v assignment) in
      let rank p=Array.fold_left max 0 (S.Model.current_bits(S.Model.fields local).(p)) in
      let exclusive=Array.make n None in
      Array.iteri(fun gi (group:Reduction.group)->if group.kind=Reduction.Exclusive then
        Array.iter(fun p->exclusive.(p)<-Some gi)group.places)(Reduction.groups plan.reduction);
      let expression_bits width constant terms=
        let grouped=Hashtbl.create 32 and summands=ref [] and offset=ref constant in
        let add rank (minimum,(term:P.summand))=
          offset:=Z.add !offset minimum;
          if Z.sign term.maximum>0 then summands:=(rank,term)::!summands in
        List.iter(fun(p,w)->match exclusive.(p) with
          | None->add (rank p) (P.place_summand local p w)
          | Some gi->Hashtbl.replace grouped gi ((p,w)::Option.value ~default:[](Hashtbl.find_opt grouped gi)))terms;
        Hashtbl.iter(fun gi weights->
          let group=(Reduction.groups plan.reduction).(gi) in
          add (rank group.places.(0)) (P.group_summand local group weights))grouped;
        let terms=List.sort(fun(a,_)(b,_)->Int.compare a b)!summands
          |> List.map(fun(_,term)->check_local();Lazy.force term.P.bits) |>Array.of_list in
        let rec sum first past=
          check_local();
          if first=past then [||] else if past-first=1 then terms.(first)
          else let middle=(first+past)/2 in S.Arithmetic.add_bits width (sum first middle) (sum middle past) f in
        S.Arithmetic.add_bits width (S.Arithmetic.constant_bits width !offset) (sum 0 (Array.length terms)) f in
      (* Compile the equality in the existing field order. An exclusive
         code contributes one weight, and a binary counter one integer.
         Memoization on the residual sum avoids a succession of large
         intermediate binary adders. *)
      let field_relation q constant =
        let weights=Array.make n Q.zero and rhs=ref constant in
        let add p coefficient=weights.(p)<-Q.add weights.(p)coefficient in
        Array.iteri(fun j coefficient->
          if Q.sign coefficient<>0 then begin
            let p=columns.(j) in
            match List.assoc_opt p (Reduction.equations plan.reduction) with
            | None->add p coefficient
            | Some equation->
              rhs:=Q.sub !rhs (Q.mul coefficient equation.constant);
              List.iter(fun(i,c)->add i (Q.mul coefficient c))equation.terms
          end)q;
        Array.iteri(fun p value->Option.iter(fun tokens->
          rhs:=Q.sub !rhs (Q.mul weights.(p)(Q.of_bigint tokens));weights.(p)<-Q.zero)value)known;
        let denominator=Array.fold_left(fun d value->Z.lcm d (Q.den value))(Q.den !rhs)weights in
        let scale value=Z.mul (Q.num value)(Z.divexact denominator (Q.den value)) in
        let remaining=scale !rhs and weights=Array.map scale weights in
        let exception Wide_counter in
        try
          let factors=Array.to_list(Reduction.groups plan.reduction) |>List.filter_map(fun group->
            check_local();
            if Array.for_all(fun p->Z.equal weights.(p) Z.zero)group.Reduction.places then None else
            let p=group.places.(0) in
            let bits=S.Model.current_bits(S.Model.fields local).(p) in
            let cube code=S.Arithmetic.all(Array.to_list(Array.mapi(fun bit variable->
              if VarsSet.mem variable active then Some(assertvar variable (Z.testbit code bit)) else None)bits)
              |>List.filter_map Fun.id) in
            let possibilities=Hashtbl.create 8 in
            let add code weight=
              let guard=cube code in
              let previous=Option.value ~default:f(Hashtbl.find_opt possibilities weight) in
              Hashtbl.replace possibilities weight (previous ||| guard) in
            (match group.kind with
             | Reduction.Counter->
               let counter=(Reduction.counters plan.reduction).(p) in
               let last=Reduction.counter_bound counter bounds.(p) in
               if Z.gt last (Z.of_int 1024) then raise Wide_counter;
               for code=0 to Z.to_int last do
                 check_local();
                 let code=Z.of_int code in
                 let tokens=Z.add counter.residue (Z.mul counter.step code) in
                 add code (Z.mul weights.(p)tokens)
               done
             | Reduction.Exclusive->
               let offset=if group.exact then 0 else 1 in
               let marked=Array.find_index(fun p->Option.fold ~none:false ~some:(fun v->Z.sign v>0)known.(p))group.places in
               (match marked with
                | Some i->add (Z.of_int(i+offset)) weights.(group.places.(i))
                | None->
                  if not group.exact then add Z.zero Z.zero;
                  Array.iteri(fun i p->if known.(p)<>Some Z.zero then add(Z.of_int(i+offset))weights.(p))group.places));
            let values=Hashtbl.to_seq possibilities |>List.of_seq |>List.sort(fun(a,_)(b,_)->Z.compare a b) in
            match values with []->raise Wide_counter | (minimum,_)::_->
              let maximum=fst(List.hd(List.rev values)) in
              Some(rank p,minimum,maximum,values)) |>List.sort(fun(a,_,_,_)(b,_,_,_)->Int.compare b a)
            |>Array.of_list in
          let size=Array.length factors in
          let lower=Array.make(size+1)Z.zero and upper=Array.make(size+1)Z.zero in
          for i=size-1 downto 0 do
            let _,minimum,maximum,_=factors.(i) in
            lower.(i)<-Z.add minimum lower.(i+1);upper.(i)<-Z.add maximum upper.(i+1)
          done;
          let cache=Array.init size(fun _->Hashtbl.create 16) in
          let rec visit i remaining=
            check_local();
            if Z.lt remaining lower.(i) || Z.gt remaining upper.(i) then f
            else if i=size then t else
            match Hashtbl.find_opt cache.(i) remaining with
            | Some result->result
            | None->
              let _,_,_,values=factors.(i) in
              let result=S.Arithmetic.any(List.map(fun(weight,guard)->
                guard &&& visit(i+1)(Z.sub remaining weight))values) in
              Hashtbl.add cache.(i) remaining result;result in
          Some(visit 0 remaining)
        with Wide_counter->None in
      List.iter(fun p->
        check_local();
        let target=index.(p) in
        if not(Hashtbl.mem pivots target) then begin
          let q=Array.make(Array.length columns)Q.zero in
          q.(target)<-Q.one;
          List.iter(fun column->
            check_local();
            let row=Hashtbl.find pivots column in
            q.(column)<-Q.neg(Row.fold(fun j coefficient sum->
              if j=column then sum else Q.add sum (Q.mul coefficient q.(j)))row Q.zero))descending;
          if List.for_all(fun row->check_local();
               Q.equal Q.zero (List.fold_left(fun sum(i,d)->Q.add sum(Q.mul q.(i)(Q.of_bigint d)))Q.zero row))rows then begin
            let constant=Array.fold_left Q.add Q.zero(Array.mapi(fun j value->Q.mul value(Q.of_bigint marking.(columns.(j))))q) in
            let relation=match field_relation q constant with Some relation->Some relation
              | None when Array.for_all(fun value->Z.equal(Q.den value)Z.one)q->
                let constant=Q.num constant in
                let terms=Array.to_list(Array.mapi(fun j value->
                  if j=target || Q.sign value=0 then None else Some(columns.(j),Z.neg(Q.num value)))q)
                  |>List.filter_map Fun.id |>List.sort(fun(a,_)(b,_)->Int.compare(rank a)(rank b)) in
                let magnitude=List.fold_left(fun sum(i,c)->Z.add sum (Z.mul(Z.abs c)bounds.(i)))
                  (Z.add(Z.abs constant)bounds.(p))terms in
                let width=1+Z.numbits magnitude in
                let expression=expression_bits width constant terms in
                let bits=S.Model.token_bits local p in
                Some(S.Arithmetic.all(List.init width(fun i->
                  let bit=if i<Array.length bits then bits.(i) else f in
                  (bit &&& expression.(i)) ||| (not' bit &&& not' expression.(i)))))
              | None->None in
            Option.iter(fun relation->
              if not(intersects seed (not' relation)) then begin
                reconstruction:= !reconstruction &&& relation;
                dropped:=field p @ !dropped
              end)relation
          end
        end)(List.rev targets))
    with Affine_budget | I.Sparse_invariant_limit->());
    !dropped,!reconstruction

  (* All passes draw from the same phase allowance. Reserve half of the
     admissible phase time for transitive applications and reconstruction;
     preparation can borrow within its half when it demonstrates progress. *)
  let phase_budget ~now ~check ~auxiliary_remaining ~materialization_estimate ~available ~backlog ~may_cross =
    let shares=if may_cross then max 4 (backlog+1) else backlog+1 in
    let quota=available/.float_of_int shares in
    let initial_limit=if shares=1 then available else
      min (available*.0.5) (available/.sqrt(float_of_int shares)) in
    let hard_limit=if shares=1 then available else
      max initial_limit (available-.max (available*.0.25)
        (float_of_int(min 2 (shares-1))*.quota)) in
    let limit=ref initial_limit in
    let credit=ref quota and spent=ref 0. and renewed=ref 0. and materialization_reserve=ref 0. in
    let extensions=ref 0 and extension_seconds=ref 0. and limit_extensions=ref 0 in
    let proof_spent=ref 0. and compaction_spent=ref 0. and population_spent=ref 0.
    and application_spent=ref 0. and materialization_spent=ref 0. and measurement_spent=ref 0. in
    let materialization_retries=ref 0 in
    let preprocessing_limit=hard_limit*.0.5 and stage_limit=hard_limit*.0.2 in
    let proof_quota=ref(min stage_limit (max (quota*.0.5) (hard_limit*.0.1))) in
    let compaction_quota=ref(min stage_limit (max (quota*.0.25) (hard_limit*.0.1))) in
    let population_floor=hard_limit*.0.1 in
    let population_quota=ref population_floor in
    let proof_estimate=ref 0.5 and compaction_estimate=ref 1. and population_estimate=ref 1.
    and application_estimate=ref 1. in
    let proof_attempts=ref 0 and certificates=ref 0 and population_members=ref 0
    and first_requests=ref 0 and first_attempts=ref 0 and retry_attempts=ref 0 in
    let probe_credit=ref None in
    let available_credit ()=min !credit !auxiliary_remaining in
    let phase_room ()=max 0. (min !auxiliary_remaining (hard_limit-. !spent)) in
    let application_remaining ()=max 0. (phase_room ()-. !materialization_reserve) in
    let application_credit ()=max 0. (available_credit ()-. !materialization_reserve) in
    let preprocessing_spent ()= !proof_spent+. !compaction_spent+. !population_spent in
    let preprocessing_room stage used =
      max 0. (min (application_remaining ())
        (min (!stage-. !used) (preprocessing_limit-.preprocessing_spent ()))) in
    let grant amount =
      let room=max 0. (min (!limit-. !spent) !auxiliary_remaining-. !credit) in
      let bonus=min amount room in
      credit:= !credit+.bonus;renewed:= !renewed+.bonus;
      bonus in
    let extend_limit amount =
      let next=min hard_limit (max !limit (!spent+. !credit+.amount)) in
      if next> !limit then begin limit:=next;incr limit_extensions end in
    let ensure_credit amount =
      let demand=max 0. (amount-.available_credit ()) in
      if demand>0. then begin
        extend_limit demand;
        let bonus=grant demand in
        if bonus>0. then begin
          incr extensions;extension_seconds:= !extension_seconds+.bonus
        end
      end in
    let run ~remaining ~used ~allowance work =
      let allowance=min allowance (remaining ()) in
      if allowance<=0. then false else
      let started=now () in
      let deadline=started+.allowance in
      let exception Auxiliary_budget in
      let check_local ()=check();if now ()>=deadline then raise Auxiliary_budget in
      Fun.protect
        ~finally:(fun()->
          let elapsed=max 0. (now ()-.started) in
          auxiliary_remaining:=max 0. (!auxiliary_remaining-.elapsed);
          credit:=max 0. (!credit-.elapsed);
          spent:= !spent+.elapsed;used:= !used+.elapsed)
        (fun()->try
          B.with_operation_check ~check:check_local (fun()->work ~check:check_local;check_local ());
          true
        with Auxiliary_budget->false) in
    let adaptive ~remaining ~used ~estimate ~initial ~maximum ~allowance work =
      let allowance=min allowance (remaining ()) in
      let before= !used in
      let finished=run ~remaining ~used ~allowance work in
      if allowance>0. then
        estimate:=min maximum (if finished then max (initial*.0.25) (2.*.(!used-.before))
          else max initial (1.5*.allowance));
      finished in
    let prepare ~stage ~used ~estimate ~initial ~maximum work =
      let room=preprocessing_room stage used in
      let allowance=min !estimate room in
      if allowance<=0. then false else begin
        ensure_credit (allowance+. !materialization_reserve);
        adaptive ~remaining:(fun()->min (application_credit ()) (preprocessing_room stage used))
          ~used ~estimate ~initial ~maximum ~allowance work
      end in
    let proof work =
      if preprocessing_room proof_quota proof_spent>0. then incr proof_attempts;
      prepare ~stage:proof_quota ~used:proof_spent ~estimate:proof_estimate
        ~initial:0.5 ~maximum:2. work in
    let compaction=prepare ~stage:compaction_quota ~used:compaction_spent ~estimate:compaction_estimate
      ~initial:1. ~maximum:6. in
    let population=prepare ~stage:population_quota ~used:population_spent ~estimate:population_estimate
      ~initial:1. ~maximum:8. in
    (* Extend an individual preparation share only on a productive result.
       The aggregate limit still protects the application reserve. *)
    let reward_stage ~ceiling stage used estimate rate =
      if rate>0. && !used>= !stage*.0.75 then
        stage:=max !stage (min ceiling (!stage+.min (hard_limit*.0.05) (max !estimate (quota*.rate)))) in
    let reward_application rate factored =
      if factored then materialization_reserve:=min !materialization_estimate (quota*.0.2);
      ignore(grant (min 8. (quota*.max 0. rate))) in
    let renew = function
      | `Proof->
        incr certificates;
        if !certificates*2>= !proof_attempts then
          reward_stage ~ceiling:stage_limit proof_quota proof_spent proof_estimate
            (float_of_int !certificates/.float_of_int(max 1 !proof_attempts))
      | `Compaction rate->
        let ceiling=preprocessing_limit-. !proof_spent-.max population_floor !population_spent in
        reward_stage ~ceiling compaction_quota compaction_spent compaction_estimate rate
      | `Population (rate,factored,members)->
        population_members:= !population_members+members;
        let ceiling=preprocessing_limit-. !proof_spent-. !compaction_spent in
        reward_stage ~ceiling population_quota population_spent population_estimate rate;
        reward_application rate factored
      | `Application (rate,factored)->reward_application rate factored in
    let untried ()=max 0 (!certificates- !population_members- !first_requests) in
    let probe_remaining room =
      if untried ()=0 then 0. else
      match !probe_credit with
      | Some credit->min room credit
      | None->let credit=room*.0.65 in probe_credit:=Some credit;credit in
    let application ~retry work =
      let room=application_remaining () in
      let pending=untried () in
      let probes=probe_remaining room in
      (* Keep the first-pass allowance for the as-yet untried certificates.
         Long retries use the other share; any unused probe credit becomes
         available to retries after every candidate has been considered. *)
      let allowance=if retry then min 12. (room-.probes) else begin
        incr first_requests;
        let fair=if pending=0 then room else probes/.float_of_int pending in
        min !application_estimate fair
      end in
      if allowance<=0. then false else begin
        ensure_credit (allowance+. !materialization_reserve);
        let allowance=min allowance (application_credit ()) in
        if allowance<=0. then false else begin
          if retry then incr retry_attempts else incr first_attempts;
          let before= !application_spent in
          Fun.protect ~finally:(fun()->
            if not retry then probe_credit:=Option.map(fun credit->
              max 0. (credit-.(!application_spent-.before)))!probe_credit)
            (fun()->adaptive ~remaining:application_credit ~used:application_spent
              ~estimate:application_estimate ~initial:1. ~maximum:12. ~allowance work)
        end
      end in
    let materialization work =
      materialization_reserve:=0.;
      let attempt desired =
        let allowance=min desired (phase_room ()) in
        ensure_credit allowance;
        let before= !materialization_spent in
        let finished=run ~remaining:available_credit ~used:materialization_spent ~allowance work in
        finished,!materialization_spent-.before in
      let finished,elapsed=attempt (max (available_credit ()) (max 0.25 !materialization_estimate)) in
      let finished,elapsed=if finished || phase_room ()<=0. then finished,elapsed
        else begin
          incr materialization_retries;
          attempt (phase_room ())
        end in
      materialization_estimate:=min 12. (max 0.25
        (if finished then 4.*.elapsed else max (2.*. !materialization_estimate) (2.*.elapsed)));
      finished in
    let measure diagrams =
      let nodes=ref 0 in
      let finished=run ~remaining:application_credit ~used:measurement_spent ~allowance:0.05
        (fun ~check->List.iter(fun root->check();nodes:= !nodes+B.count_nodes root)diagrams) in
      if finished then Some !nodes else None in
    let budgets ()=[
      "phase_auxiliary_budget_remaining",`Float !auxiliary_remaining;
      "phase_auxiliary_shared_budget_remaining",`Float !auxiliary_remaining;
      "phase_auxiliary_phase_quota",`Float quota;
      "phase_auxiliary_phase_limit",`Float !limit;
      "phase_auxiliary_phase_hard_limit",`Float hard_limit;
      "phase_auxiliary_phase_limit_extensions",`Int !limit_extensions;
      "phase_auxiliary_phase_spent",`Float !spent;
      "phase_auxiliary_phase_renewed",`Float !renewed;
      "phase_auxiliary_phase_extensions",`Int !extensions;
      "phase_auxiliary_phase_extension_seconds",`Float !extension_seconds;
      "phase_auxiliary_proof_quota",`Float !proof_quota;
      "phase_auxiliary_proof_spent",`Float !proof_spent;
      "phase_auxiliary_proof_remaining",`Float(preprocessing_room proof_quota proof_spent);
      "phase_auxiliary_compaction_quota",`Float !compaction_quota;
      "phase_auxiliary_compaction_spent",`Float !compaction_spent;
      "phase_auxiliary_population_quota",`Float !population_quota;
      "phase_auxiliary_population_spent",`Float !population_spent;
      "phase_auxiliary_preprocessing_quota",`Float preprocessing_limit;
      "phase_auxiliary_preprocessing_spent",`Float(preprocessing_spent ());
      "phase_auxiliary_application_budget_remaining",`Float !auxiliary_remaining;
      "phase_auxiliary_application_quota",`Float(hard_limit-.preprocessing_limit);
      "phase_auxiliary_application_remaining",`Float(application_remaining ());
      "phase_auxiliary_application_credit",`Float(application_credit ());
      "phase_auxiliary_transitive_spent",`Float !application_spent;
      "phase_auxiliary_transitive_first_requests",`Int !first_requests;
      "phase_auxiliary_transitive_first_attempts",`Int !first_attempts;
      "phase_auxiliary_transitive_retry_attempts",`Int !retry_attempts;
      "phase_auxiliary_transitive_untried",`Int(untried ());
      "phase_auxiliary_transitive_probe_credit",`Float(if untried ()=0 then 0. else Option.value ~default:0. !probe_credit);
      "phase_auxiliary_measurement_spent",`Float !measurement_spent;
      "phase_auxiliary_materialization_reserve",`Float !materialization_reserve;
      "phase_auxiliary_materialization_estimate",`Float !materialization_estimate;
      "phase_auxiliary_materialization_spent",`Float !materialization_spent;
      "phase_auxiliary_materialization_retries",`Int !materialization_retries] in
    let compact_closed rate=reward_application rate false in
    budgets,proof,application,materialization,compaction,population,measure,renew,compact_closed

  let solve ~check ~progress ?(on_states_complete=ignore) ~backend ~known_max_tokens ~known_max_place global net config plan =
    let started=Unix.gettimeofday() in
    let known_max_tokens=match known_max_tokens with
      | Some _->known_max_tokens
      | None->Reduction.attained_initial_total ~check net plan.reduction in
    let plan=match known_max_tokens with None->plan|Some cap->
      {plan with sums=add_total_sum net cap plan.sums} in
    let ordered=phase_order plan global in
    let order=if ordered==global then "original" else "process-contiguous" in
    let global=ordered in
    progress "phase_compile" [];
    let model=S.Compile.compile_prepared ~check ~progress:(fun step->progress "phase_compile" ["compile_step",`String step])
      ~backend ~automatic:true ~defer_event_relations:true
      ~and_exists_many:B.and_exists_many ~and_exists_assign:B.and_exists_assign ~and_exists_assign_except:B.and_exists_assign_except global net config in
    let fields=Array.map(fun (group:Reduction.group)->S.Model.current_bits (S.Model.fields model).(group.places.(0)))
      (Reduction.groups plan.reduction) in
    let frame key =
      let values=fixed_values ~check plan key in
      {values;fixed=active_bits ~check plan.reduction fields values} in
    let size=Array.length plan.family and total=(Array.length plan.family+1)*plan.stride in
    let index(count,mask)=count*plan.stride+mask in
    let keys=Array.init total(fun i->i/plan.stride,i mod plan.stride) in
    let rec popcount n=if n=0 then 0 else 1+popcount(n land(n-1)) in
    Array.sort(fun (a,b)(c,d)->compare (a+popcount b,a,b)(c+popcount d,c,d))keys;
    let pending=Array.make total None and frames=Array.make total None in
    let stabilizers=Array.init(size+1)(fun count->lazy(stabilizer_generators ~check plan count)) in
    let get_frame key=let i=index key in match frames.(i) with
      | Some frame->frame
      | None->let frame=frame key in frames.(i)<-Some frame;frame in
    let initial_frame=get_frame(0,0) in
    let initial=restrict_constants initial_frame.fixed (S.Model.initial model) in
    if equals initial f then raise(Reject "empty_initial_phase");
    pending.(0)<-Some{seed=initial;quotients=[];
      may=Array.map(fun(p:Petri.place)->Z.sign p.initial>0)net.places};
    let by_id=Hashtbl.create(Array.length net.transitions) in
    Array.iteri(fun i (tr:Petri.transition)->Hashtbl.add by_id tr.id i)net.transitions;
    let events=Array.make(Array.length net.transitions)None in
    Array.iter(fun event->events.(Hashtbl.find by_id (S.Model.event_id event))<-Some event)(S.Model.events model);
    let totals=ref Z.zero and arcs=ref Z.zero and max_tokens=ref(Option.value ~default:Z.zero known_max_tokens)
    and max_place=ref(Option.value ~default:Z.zero known_max_place) in
    let phases=ref 0 and peak_bits=ref 0 and peak_internal=ref 0 in
    let auxiliary_fraction=0.15 in
    let auxiliary_remaining=ref (config.Config.timeout*.auxiliary_fraction) in
    let materialization_estimate=ref 1. in
    let auxiliary_history=ref [] in
    let publish ?(extra=[]) step key bits internal components=progress step (["completed_phases",`Int !phases;
      "phase",`List[`Int(fst key);`Int(snd key)];"phase_variables",`Int bits;
      "phase_order",`String order;
      "phase_internal_transitions",`Int internal;"phase_components",`Int components;"enumerated_states",`String(Z.to_string !totals);
      "enumerated_transitions",`String(Z.to_string !arcs);"elapsed",`Float(Unix.gettimeofday()-.started);
      "phase_auxiliary_history",`List(List.rev_map snd !auxiliary_history)] @ extra) in
    let cube bindings=S.Arithmetic.all(List.map(fun(v,value)->assertvar v value)bindings) in
    let metric_max reached bits upper =
      let lo=ref Z.zero and hi=ref upper in
      while Z.lt !lo !hi do check();let mid=Z.succ(Z.div(Z.add !lo !hi)(Z.of_int 2)) in
        if intersects reached (not'(S.Arithmetic.bits_le bits (Z.pred mid))) then lo:=mid else hi:=Z.pred mid done;
      !lo in
    Array.iter(fun key->
      check();let slot=index key in
      match pending.(slot) with None->()|Some entry->
      pending.(slot)<-None;
      let entry_quotients=List.length entry.quotients in
      let entry_started=Unix.gettimeofday() in
      List.iter(fun(_,transfer)->check();
        entry.seed<-entry.seed ||| transfer.S.expand_quotient transfer.quotient_root)entry.quotients;
      entry.quotients<-[];
      let entry_quotient_details=[
        "phase_auxiliary_entry_quotients",`Int entry_quotients;
        "phase_auxiliary_entry_quotient_seconds",`Float(Unix.gettimeofday()-.entry_started)] in
      if not(equals entry.seed f) then begin
        let static=get_frame key in
        let values=Array.copy static.values and may=entry.may in
        Array.iteri(fun p value->Option.iter(fun v->may.(p)<-Z.sign v>0)value)values;
        let kinds=Array.mapi(fun ti _->edge plan key ti)net.transitions in
        let disabled=Reduction.disabled_transitions plan.reduction in
        (* Forward support closure is a cheap overapproximation of the
           internal reachable markings, seeded by all arriving phase edges. *)
        let changed=ref true in
        while !changed do
          changed:=false;
          Array.iteri(fun ti (tr:Petri.transition)->check();
            if kinds.(ti)=Internal && not disabled.(ti) && possible values may tr then
              List.iter(fun(p,_)->if not may.(p) && values.(p)<>Some Z.zero then begin may.(p)<-true;changed:=true end)tr.post)net.transitions
        done;
        Array.iteri(fun p possible->if not possible && Option.is_none values.(p) then values.(p)<-Some Z.zero)may;
        let internal=Array.mapi(fun ti tr->kinds.(ti)=Internal && not disabled.(ti) && possible values may tr)net.transitions in
        let previous=active_bits ~check plan.reduction fields values in
        let deadline=Unix.gettimeofday()+.min 2. (config.Config.timeout/.float_of_int total*.0.15) in
        let bounds=phase_bounds ~check ~deadline ?max_place:known_max_place plan model static values internal entry.seed in
        Array.iteri(fun p upper->if Z.equal upper Z.zero && Option.is_none values.(p) then begin
          values.(p)<-Some Z.zero;may.(p)<-false
        end)bounds;
        let internal=Array.mapi(fun ti tr->internal.(ti) && possible values may tr)net.transitions in
        let fixed=active_bits ~check ~upper:bounds plan.reduction fields values in
        let restrict=restrict_constants fixed in
        let bound_bits=List.length fixed-List.length previous in
        let count_internal=Array.fold_left(fun n yes->if yes then n+1 else n)0 internal in
        let local=S.Phase.specialize_phase ~check ~fixed ~known:values ~restrict_constants ~restrict ~keep:(fun id->internal.(Hashtbl.find by_id id)) ~seed:entry.seed model in
        if equals (S.Model.initial local) f then raise(Reject "empty_specialized_seed");
        let bits=List.length(S.Model.vars local) in peak_bits:=max !peak_bits bits;peak_internal:=max !peak_internal count_internal;
        let components=S.Model.phase_component_count local in
        publish ~extra:["phase_bound_bits_removed",`Int bound_bits] "phase_closure" key bits count_internal components;
        let deadline=Unix.gettimeofday()+.min 5. (max 0.1 (config.timeout/.float_of_int total*.0.25)) in
        let drop,reconstruction=phase_affine ~check ~deadline plan local values bounds internal in
        let closure=if drop=[] then local else S.Phase.project_phase ~drop local in
        let closure_bits=List.length(S.Model.vars closure) in
        let dropped_places=Array.map(fun field->Array.exists(fun v->List.mem v drop)(S.Model.current_bits field))(S.Model.fields local) in
        let affine_details=["phase_bound_bits_removed",`Int bound_bits;
          "phase_affine_bits_removed",`Int(List.length drop);
          "phase_affine_places",`List(Array.to_list(Array.mapi(fun p dropped->
            if dropped then Some(`String net.places.(p).id)else None)dropped_places) |>List.filter_map Fun.id)] in
        let next_report=ref 0. in
        let auxiliary_snapshot=ref [] in
        let backlog=Array.fold_left(fun n entry->if Option.is_some entry then n+1 else n)0 pending in
        let may_cross=Array.exists Fun.id (Array.mapi(fun ti tr->
          match kinds.(ti) with
          | Crossing _->not disabled.(ti) && possible values may tr
          | _->false)net.transitions) in
        let budgets,auxiliary_budget,application_budget,materialization_budget,compaction_budget,population_budget,
            measure_nodes,renew_budget,on_compact_closure=
          let wall=max 0. (config.timeout-.(Unix.gettimeofday()-.started)) in
          let available=min !auxiliary_remaining (wall*.auxiliary_fraction) in
          phase_budget ~now:Unix.gettimeofday ~check ~auxiliary_remaining ~materialization_estimate
            ~available ~backlog ~may_cross in
        let on_round round=
          let now=Unix.gettimeofday() in
          if now>= !next_report then begin
            next_report:=now+.10.;
            publish ~extra:(["phase_round",`Int round;"phase_images",`Int(S.Diagnostics.images closure)]@affine_details@ !auxiliary_snapshot)
              "phase_closure" key closure_bits count_internal components
          end in
        let on_auxiliary step fields=
          let fields=fields@budgets ()@entry_quotient_details in
          auxiliary_snapshot:=fields;
          let entry=`Assoc(["phase",`List[`Int(fst key);`Int(snd key)];
            "step",`String step;"phase_variables",`Int closure_bits] @ fields) in
          auxiliary_history:=(key,entry)::List.remove_assoc key !auxiliary_history;
          if (step<>"proofs" && step<>"compact" && step<>"population" &&
              step<>"applications" && step<>"retries") || Unix.gettimeofday()>= !next_report then begin
            next_report:=Unix.gettimeofday()+.10.;
            publish ~extra:(affine_details@fields) ("phase_auxiliary_"^step) key closure_bits count_internal components
          end in
        publish ~extra:affine_details "phase_closure" key closure_bits count_internal components;
        let auxiliary=S.Phase.explore_phase_auxiliary ~check ~budget:auxiliary_budget ~intersects
          ~application_budget:(application_budget ~retry:false)
          ~retry_application_budget:(application_budget ~retry:true) ~materialization_budget
          ~compaction_budget ~population_budget ~renew_budget ~measure_nodes
          ~persistent_population:true ~on_compact_closure ~and_exists_many
          ~phase_symmetries:(Lazy.force stabilizers.(fst key)) ~phase_fixed:fixed
          ~variable_limit:(min (Z.to_int Config.symbolic_variable_limit) (Config.variable_capacity backend))
          ~on_round ~on_auxiliary closure in
        let affine_details=affine_details @ auxiliary.auxiliary_details @ budgets () in
        let projected=lazy(auxiliary.restore ()) in
        let reached=lazy(if drop=[] then Lazy.force projected else Lazy.force projected &&& reconstruction) in
        let weight=choose size (fst key) in
        let count variables root=Z.of_string(count_exact variables root) in
        (* The certified affine relation is functional, so counting the
           reduced coordinates already gives the exact phase cardinality. *)
        totals:=Z.add !totals(Z.mul weight(auxiliary.count_states ()));
        (* Every enabled original transition counts, including those whose
           destination is represented by a different symmetric crossing. *)
        publish ~extra:affine_details "phase_count" key closure_bits count_internal components;
        let active_pre pre=List.filter(fun(p,_)->Option.is_none values.(p))pre in
        let phase_guard pre=S.Arithmetic.all(List.map(fun(p,w)->not'(S.Arithmetic.bits_le(S.Model.token_bits local p)(Z.pred w)))pre) in
        let reads_drop pre=List.exists(fun(p,_)->dropped_places.(p))pre in
        let enabled pre condition=if reads_drop pre then intersects (Lazy.force reached) condition
          else auxiliary.intersects_where condition in
        let advancing=Array.to_list(Array.mapi(fun ti (tr:Petri.transition)->
          check();
          if disabled.(ti) || not(possible values may tr) then None else
          match kinds.(ti) with
          | Crossing target->
            let pre=active_pre tr.pre in
            let condition=phase_guard pre in
            if enabled pre condition then Some(ti,tr,target,condition)else None
          | _->None)net.transitions) |>List.filter_map Fun.id in
        (* Once every reachable phase has been closed, cardinality is exact.
           Publish it before the potentially expensive final firing count. *)
        if advancing=[] && Array.for_all Option.is_none pending then on_states_complete !totals;
        let counts=Hashtbl.create 64 in
        Array.iteri(fun ti (tr:Petri.transition)->check();
          if not disabled.(ti) && possible values may tr then begin
            let multiplicity=Option.value ~default:0(Hashtbl.find_opt counts tr.pre) in
            Hashtbl.replace counts tr.pre (multiplicity+1)
          end)net.transitions;
        let conditioned=Hashtbl.create 64 in
        List.iter(fun(pre,multiplicity)->
          let pre=active_pre pre in
          let previous=Option.value ~default:0(Hashtbl.find_opt conditioned pre) in
          Hashtbl.replace conditioned pre (previous+multiplicity))
          (guard_orbits ~check (Lazy.force stabilizers.(fst key)) counts);
        let firings=Hashtbl.fold(fun pre multiplicity sum->check();
          let condition=phase_guard pre in
          let cardinality=if reads_drop pre then count (S.Model.vars local) (Lazy.force reached &&& condition)
            else auxiliary.count_where condition in
          Z.add sum (Z.mul(Z.of_int multiplicity)cardinality))conditioned Z.zero in
        arcs:=Z.add !arcs(Z.mul weight firings);
        if Option.is_none known_max_place then Array.iteri(fun p upper->check();
          if Z.gt upper !max_place then max_place:=Z.max !max_place(metric_max (Lazy.force reached) (S.Model.token_bits local p)upper)) (S.Model.bounds local);
        if Option.is_none known_max_tokens then begin
          let names=Array.to_list(Array.map(fun(p:Petri.place)->p.id)net.places) in
          let value=List.assoc "total" (P.upper_bounds ~check local (Lazy.force reached) ["total",names]) in
          max_tokens:=Z.max !max_tokens value
        end;
        let source_cube=lazy(cube fixed) in
        publish ~extra:affine_details "phase_transfer" key closure_bits count_internal components;
        let quotient_transfers=ref 0 in
        List.iter(fun (ti,(tr:Petri.transition),target,condition)->check();
            let event=Option.get events.(ti) in
              let overflow=restrict(S.Model.event_overflow event) in
              if not(equals overflow f) && intersects (Lazy.force reached) overflow then
                Status.fail Status.Bound_exceeded "phase crossing exceeds its certified domain";
              let destination=get_frame target in
              let target_restrict=restrict_constants destination.fixed in
              let target_bits=VarsMap.from_list destination.fixed in
              let successor,quotient=match S.Model.event_update event with
                | S.Simple update->
                  let written=VarsSet.from_list update.overwritten in
                  let unchanged=List.filter(fun(v,_)->not(VarsSet.mem v written))destination.fixed in
                  let restored=List.filter(fun(v,_)->not(VarsSet.mem v written) && not(VarsMap.mem v target_bits))fixed in
                  let condition=condition &&& not' overflow &&& restrict(cube unchanged) &&& reconstruction in
                  let assigned=target_restrict update.assigned &&& cube restored in
                  let vars=VarsSet.from_list(update.overwritten@List.map fst unchanged@List.map fst restored) in
                  (match auxiliary.transfer_quotient ~reads:[condition;assigned] ~writes:vars
                     (fun root->and_exists_assign vars root condition assigned) with
                   | Some transfer->transfer.quotient_root,Some transfer
                   | None->and_exists_assign vars (Lazy.force projected) condition assigned,None)
                | _->
                  let source_condition=condition &&& reconstruction &&& Lazy.force source_cube in
                  let writes=VarsSet.from_list(S.Model.event_write_set event@List.map fst destination.fixed) in
                  let apply root=target_restrict(S.Image.image ~guarded:true model event (root &&& source_condition)) in
                  (match auxiliary.transfer_quotient ~reads:[source_condition;S.Model.event_overflow event] ~writes apply with
                   | Some transfer->transfer.quotient_root,Some transfer
                   | None->apply (Lazy.force projected),None) in
              let destination_slot=index target in
              if equals successor f then raise(Reject "enabled_crossing_has_no_destination");
              begin
                let next=match pending.(destination_slot) with
                  | Some next->next
                  | None->let next={seed=f;quotients=[];may=Array.make(Array.length may)false} in
                    pending.(destination_slot)<-Some next;next in
                (match quotient with
                | None->next.seed<-next.seed ||| successor
                | Some transfer->
                  incr quotient_transfers;
                  let matching (source,other)=source=key && other.S.quotient_key=transfer.quotient_key in
                  match List.find_opt matching next.quotients with
                  | Some(_,other)->
                    let union={other with S.quotient_root=other.quotient_root ||| successor} in
                    next.quotients<-(key,union)::List.filter(fun entry->not(matching entry))next.quotients
                  | None->next.quotients<-(key,transfer)::next.quotients);
                Array.iteri(fun p yes->if yes then next.may.(p)<-true)may;
                List.iter(fun(p,_)->next.may.(p)<-true)tr.post
              end)advancing;
        incr phases;frames.(slot)<-None;
        let transfer_detail="phase_auxiliary_quotient_transfers",`Int !quotient_transfers in
        (match List.assoc_opt key !auxiliary_history with
         | Some(`Assoc fields)->
           auxiliary_history:=(key,`Assoc(transfer_detail::fields))::List.remove_assoc key !auxiliary_history
         | _->());
        publish ~extra:(("phase_auxiliary_quotient_transfers",`Int !quotient_transfers)::affine_details)
          "phase_complete" key closure_bits count_internal components
      end)keys;
    {states= !totals;transitions= !arcs;max_tokens= !max_tokens;max_place= !max_place;
      phases= !phases;peak_bits= !peak_bits;peak_internal= !peak_internal}
end
