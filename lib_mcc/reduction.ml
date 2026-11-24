(* Structural reductions. All arithmetic certificates are rechecked on the
   original incidence matrix; discovery is a bounded heuristic, never a proof. *)
type kind = Counter | Exclusive | Conserved | Alias
type group = { places:int array; coefficients:Z.t array; kind:kind; exact:bool; total:Z.t }
type t = { groups:group array; constants:Z.t option array; bounds:Z.t array; certified:bool array; initial_floor:bool array;
           transition_representative:int array; disabled_transitions:bool array;
           invariant_rank:int; positive_invariant_search_complete:bool;
           before:Z.t; after:Z.t; tightened:int; certificates:int; searched:int; truncated:bool }
let width encoding bound =
 if Z.equal bound Z.zero then Z.zero else
 if encoding="one-hot" then Z.succ bound else Z.of_int(Z.numbits bound)
let sum _net ids get=Array.fold_left(fun n i->Z.add n (get i)) Z.zero ids
let prove net ids =
 let exact=ref true in
 let valid=Array.for_all(fun (tr:Petri.transition)->
   let delta=sum net ids (fun i->Z.sub tr.post.(i) tr.pre.(i)) in
   if not(Z.equal delta Z.zero) then exact:=false; Z.sign delta<=0)net.Petri.transitions in
 valid, !exact
let analyze ?(check=(fun()->())) ?floor_bounds net config =
 let n=Array.length net.Petri.places in
 let reduction_net={Petri_reduction.Net.places=Array.map(fun (p:Petri.place)->{Petri_reduction.Net.id=p.id;initial=p.initial})net.places;
   transitions=Array.map(fun (tr:Petri.transition)->{Petri_reduction.Net.id=tr.id;pre=Array.copy tr.pre;post=Array.copy tr.post})net.transitions} in
 let structural=Petri_reduction.Engine.reduce ~check reduction_net in
 let floor_bounds=match floor_bounds with
  | None->Array.make n config.Config.bound
  | Some bounds when Array.length bounds=n->bounds
  | Some _->invalid_arg "Reduction.analyze: floor bounds length mismatch" in
 let constants=Array.make n None in
 Array.iteri(fun i (p:Petri.place)->
   constants.(i)<-List.assoc_opt p.id structural.Petri_reduction.Engine.property_mapping.Petri_reduction.Properties.constant_places
 )net.places;
 let known=Array.map Option.is_some constants in
 (* An uncertified domain must at least contain the given initial marking.
    This is a starting domain, not a boundedness certificate: overflow checks
    remain mandatory. Explicit uniform limits retain their original meaning. *)
 let bounds=Array.init n(fun i->match constants.(i) with
   | None->if config.Config.bounds="uniform" then config.bound else Z.max floor_bounds.(i) net.places.(i).initial
   | Some v->if config.bounds="uniform" then Z.min config.bound v else v) in
 let effects=Array.make n [] and negative=Array.make (Array.length net.transitions) [] in
 Array.iteri(fun t (tr:Petri.transition)->check();Array.iteri(fun i pre->let d=Z.sub tr.post.(i) pre in
   if Z.sign d<>0 then effects.(i)<-(t,d)::effects.(i);
   if Z.sign d<0 then negative.(t)<-i::negative.(t))tr.pre)net.transitions;
 let candidates=ref [] and certificates=ref 0 in
 let seen=Hashtbl.create 32 in
 let add ids =
   let ids=Array.of_list(List.sort_uniq Int.compare ids) in
   if Array.length ids>1 && not(Hashtbl.mem seen ids) then begin
     Hashtbl.add seen ids ();check();
     let valid,exact=prove net ids in
     if valid then begin
       incr certificates;
       let total=sum net ids (fun i->net.places.(i).initial) in
       Array.iter(fun i->bounds.(i)<-(if known.(i) || config.bounds="uniform" then Z.min bounds.(i) total else total);known.(i)<-true;
         if Z.equal total Z.zero then constants.(i)<-Some Z.zero)ids;
       candidates:=(ids,total,exact)::!candidates
     end
   end in
 Array.iter(fun (vector:Z.t array)->
   if Array.for_all(fun c->Z.equal c Z.zero || Z.equal c Z.one)vector then
     add(Array.to_list(Array.mapi(fun i c->i,c)vector)|>List.filter_map(fun(i,c)->if Z.equal c Z.one then Some i else None))
 ) structural.Petri_reduction.Engine.invariants.Petri_reduction.Invariants.nonnegative;
 (* Connected incidence components yield conservation laws without elimination. *)
 let parent=Array.init n Fun.id in
 let rec find i=if parent.(i)=i then i else let r=find parent.(i) in parent.(i)<-r;r in
 Array.iter(fun (tr:Petri.transition)->
   let first=ref None in Array.iteri(fun i pre->if not(Z.equal pre tr.post.(i)) then
     match !first with None->first:=Some i | Some j->parent.(find i)<-find j)tr.pre)net.transitions;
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
 (* Discover exclusive groups by closing positive incidence with consuming
    places. Hard work limits keep preprocessing bounded on enormous nets. *)
 let searched=ref 0 and work=ref 0 and truncated=ref false in
 let seeds=Array.to_list(Array.init n Fun.id) |> List.filter(fun i->constants.(i)=None && Z.leq net.places.(i).initial Z.one) in
 let seeds=List.sort(fun a b->let c=Z.compare net.places.(b).initial net.places.(a).initial in if c=0 then Int.compare a b else c)seeds in
 List.iter(fun seed->
  if !searched>=256 || !work>=50000 then truncated:=true else begin
   incr searched;check();
   let members=Hashtbl.create 16 and delta=Hashtbl.create 16 and total=ref Z.zero and ids=ref [] in
   let insert i=Hashtbl.add members i ();ids:=i::!ids;total:=Z.add !total net.places.(i).initial;
     List.iter(fun (t,d)->Hashtbl.replace delta t (Z.add d (Option.value ~default:Z.zero (Hashtbl.find_opt delta t))))effects.(i) in
   insert seed;
   let rec close () =
    let positive=Hashtbl.to_seq delta |> List.of_seq |> List.filter(fun (_,d)->Z.sign d>0) |> List.sort compare in
    match positive with
    | []->add !ids
    | (t,_)::_ when List.length !ids<64 && !work<50000->
      let choices=List.filter(fun i->incr work;not(Hashtbl.mem members i) && constants.(i)=None && Z.leq (Z.add !total net.places.(i).initial) Z.one)negative.(t) in
      let score i=List.fold_left(fun score (t,d)->let old=Option.value ~default:Z.zero (Hashtbl.find_opt delta t) in
        Z.add score (Z.sub (Z.max Z.zero (Z.add old d)) (Z.max Z.zero old)))Z.zero effects.(i) in
      (match List.sort(fun a b->let c=Z.compare(score a)(score b) in if c=0 then Int.compare a b else c)choices with
       | []->() | i::_->insert i;close())
    | _->truncated:=true in close()
  end)seeds;
 (* Equal place rows preserve equal markings. If their common sum never
    increases, the initial value is a certified individual upper bound. *)
 let alias_groups=Hashtbl.create 16 in
 List.iter(fun (id,representative)->
   let rep=Petri.place_index net representative and member=Petri.place_index net id in
   Hashtbl.replace alias_groups rep (member::Option.value ~default:[rep](Hashtbl.find_opt alias_groups rep))
 ) structural.Petri_reduction.Engine.property_mapping.Petri_reduction.Properties.place_aliases;
 let alias_groups=Hashtbl.to_seq alias_groups |> List.of_seq |> List.map(fun(rep,members)->Array.of_list(List.sort_uniq Int.compare(rep::members))) in
 List.iter(fun ids->
   if Array.length ids>1 then begin
     let monotone=Array.for_all(fun (tr:Petri.transition)->
       Array.fold_left(fun d i->Z.add d(Z.sub tr.post.(i)tr.pre.(i)))Z.zero ids |> fun d->Z.sign d<=0)net.transitions in
     if monotone then begin
       let common=net.places.(ids.(0)).initial in
       Array.iter(fun i->bounds.(i)<-Z.min bounds.(i) common;known.(i)<-true)ids
     end
   end
 ) alias_groups;
 let weighted_candidates=List.filter_map(fun (g:Petri_reduction.Agglomeration.group)->
   let members=Array.to_list(Array.mapi(fun j i->i,g.coefficients.(j))g.places)
     |> List.filter(fun(i,_)->constants.(i)=None) in
   let removed=Array.to_list(Array.mapi(fun j i->i,g.coefficients.(j))g.places)
     |> List.fold_left(fun total(i,c)->match constants.(i) with None->total|Some value->Z.add total(Z.mul c value))Z.zero in
   let total=Z.sub g.total removed in
   let places=Array.of_list(List.map fst members) and coefficients=Array.of_list(List.map snd members) in
   let has_unit=Array.exists(fun c->Z.equal c Z.one)coefficients in
   let weighted=Array.exists(fun c->not(Z.equal c Z.one))coefficients in
   if Array.length places<2 || not has_unit || not weighted || Z.sign total<0 then None
   else Some(places,coefficients,total)
 ) structural.Petri_reduction.Engine.groups in
 List.iter(fun(places,coefficients,total)->Array.iteri(fun j i->
   let certified_bound=Z.div total coefficients.(j) in
   bounds.(i)<-(if known.(i) || config.bounds="uniform" then Z.min bounds.(i) certified_bound else certified_bound);
   known.(i)<-true)places)weighted_candidates;
 let cost ids=Array.fold_left(fun n i->Z.add n (if constants.(i)<>None then Z.zero else width config.encoding bounds.(i)))Z.zero ids in
 let options=List.filter_map(fun (ids,total,exact)->
   let removed=Array.fold_left(fun n i->match constants.(i) with None->n | Some v->Z.add n v)Z.zero ids in
   let ids=Array.of_list(Array.to_list ids |> List.filter(fun i->constants.(i)=None)) in
   let total=Z.sub total removed in
   if Array.length ids<2 then None else
   if Z.leq total Z.one then
     let bits=Z.of_int(Z.numbits(Z.of_int(Array.length ids-(if exact then 1 else 0)))) in
     Some({places=ids;coefficients=Array.make(Array.length ids)Z.one;kind=Exclusive;exact;total},Z.sub (cost ids)bits)
   else if exact then begin
     (* Eliminate the widest place; reconstruct it from the conserved sum. *)
     Array.sort(fun a b->let c=Z.compare (width config.encoding bounds.(b)) (width config.encoding bounds.(a)) in if c=0 then Int.compare a b else c)ids;
     Some({places=ids;coefficients=Array.make(Array.length ids)Z.one;kind=Conserved;exact=true;total},width config.encoding bounds.(ids.(0)))
   end else None)!candidates in
 let alias_options=List.filter_map(fun ids->
   let ids=Array.to_list ids |> List.filter(fun i->constants.(i)=None) |> Array.of_list in
   if Array.length ids<2 then None else
   if not(Array.for_all(fun i->Z.equal bounds.(i) bounds.(ids.(0)))ids) then None else
   let saving=Z.mul(Z.of_int(Array.length ids-1))(width config.encoding bounds.(ids.(0))) in
   if Z.sign saving<=0 then None else Some({places=ids;coefficients=Array.make(Array.length ids)Z.one;kind=Alias;exact=true;total=net.places.(ids.(0)).initial},saving)
 ) alias_groups in
 let weighted_options=List.filter_map(fun(places,coefficients,total)->
   let pivots=Array.to_list(Array.mapi(fun i coefficient->i,coefficient)coefficients)
     |> List.filter(fun(_,coefficient)->Z.equal coefficient Z.one) in
   match pivots with
   | []->None
   | first::rest->
     let pivot=List.fold_left(fun best candidate->
       let i,_=candidate and b,_=best in
       if Z.gt(width config.encoding bounds.(i))(width config.encoding bounds.(b)) then candidate else best)first rest |> fst in
     let order=pivot::(List.init(Array.length places)Fun.id |> List.filter((<>)pivot)) in
     let places=Array.of_list(List.map(fun i->places.(i))order) in
     let coefficients=Array.of_list(List.map(fun i->coefficients.(i))order) in
     let saving=width config.encoding bounds.(places.(0)) in
     if Z.sign saving<=0 then None else
     Some({places;coefficients;kind=Conserved;exact=true;total},saving)
 )weighted_candidates in
 let options=options @ alias_options @ weighted_options in
 let options=List.sort(fun (a,sa)(b,sb)->let c=Z.compare sb sa in if c=0 then compare a.places b.places else c)options in
 let used=Array.init n(fun i->constants.(i)<>None) and groups=ref [] in
 List.iter(fun (g,saving)->if Z.sign saving>0 && Array.for_all(fun i->not used.(i))g.places then
   (groups:=g::!groups;Array.iter(fun i->used.(i)<-true)g.places))options;
 Array.iteri(fun i taken->if not taken then groups:={places=[|i|];coefficients=[|Z.one|];kind=Counter;exact=false;total=bounds.(i)}::!groups)used;
 let groups=Array.of_list(List.sort(fun a b->Int.compare (Array.fold_left min max_int a.places) (Array.fold_left min max_int b.places)) !groups) in
 let after=Array.fold_left(fun acc g->let bits=match g.kind with
   | Counter->width config.encoding bounds.(g.places.(0))
   | Exclusive->Z.of_int(Z.numbits(Z.of_int(Array.length g.places-(if g.exact then 1 else 0))))
   | Alias->width config.encoding bounds.(g.places.(0))
   | Conserved->Array.fold_left(fun acc i->if i=g.places.(0) then acc else Z.add acc (width config.encoding bounds.(i)))Z.zero g.places in
   Z.add acc (Z.mul (Z.of_int 2)bits))Z.zero groups in
 let initial_floor=Array.init n(fun i->config.bounds<>"uniform" && not known.(i) && Z.gt net.places.(i).initial config.bound) in
 let transition_representative=Array.init(Array.length net.transitions)Fun.id in
 let transition_index=Hashtbl.create(Array.length net.transitions) in
 Array.iteri(fun i (tr:Petri.transition)->Hashtbl.add transition_index tr.id i)net.transitions;
 Array.iteri(fun i (tr:Petri.transition)->match List.assoc_opt tr.id structural.Petri_reduction.Engine.property_mapping.Petri_reduction.Properties.transition_aliases with
   | None->() | Some representative->transition_representative.(i)<-Hashtbl.find transition_index representative
 )net.transitions;
 let disabled_transitions=Array.map(fun (tr:Petri.transition)->List.mem tr.id
   structural.Petri_reduction.Engine.property_mapping.Petri_reduction.Properties.disabled_transitions)net.transitions in
 {groups;constants;bounds;certified=known;initial_floor;transition_representative;disabled_transitions;
  invariant_rank=Array.length structural.Petri_reduction.Engine.invariants.Petri_reduction.Invariants.basis;
  positive_invariant_search_complete=structural.invariants.nonnegative_complete;
  before=Z.mul (Z.of_int(2*n)) (let maximum=Array.fold_left Z.max config.bound bounds in if config.encoding="one-hot" then Z.succ maximum else Z.of_int(max 1(Z.numbits maximum)));
  after;tightened=Array.fold_left(fun n b->if Z.lt b config.bound then n+1 else n)0 bounds;certificates= !certificates;searched= !searched;truncated= !truncated}
let to_json ?required net r =
 let required=Option.value ~default:r.after required in
 let ids g=`List(Array.to_list(Array.map(fun i->`String net.Petri.places.(i).id)g.places)) in
 `Assoc["variables_before",`String(Z.to_string r.before);"variables_after",`String(Z.to_string required);
 "paired_variables_after",`String(Z.to_string r.after);
 "admissible",`Bool(Z.leq required (Z.of_int 256));
 "initial_within_bounds",`Bool(Array.for_all Fun.id(Array.mapi(fun i (p:Petri.place)->Z.leq p.initial r.bounds.(i))net.Petri.places));
 "constant_places",`Int(Array.fold_left(fun n v->if v=None then n else n+1)0 r.constants);
 "tightened_bounds",`Int r.tightened;
 "certified_place_bounds",`Int(Array.fold_left(fun n b->if b then n+1 else n)0 r.certified);
 "initial_floor_places",`Int(Array.fold_left(fun n b->if b then n+1 else n)0 r.initial_floor);
 "certificates",`Int r.certificates;"discovery_seeds",`Int r.searched;"discovery_truncated",`Bool r.truncated;
 "p_invariant_rank",`Int r.invariant_rank;"positive_p_invariant_search_complete",`Bool r.positive_invariant_search_complete;
 "bounds",`List(Array.to_list(Array.mapi(fun i b->`Assoc["place",`String net.places.(i).id;"bound",`String(Z.to_string b);"certificate",`Bool r.certified.(i);"initial_floor",`Bool r.initial_floor.(i)])r.bounds));
 "groups",`List(Array.to_list(Array.map(fun g->`Assoc["places",ids g;
   "coefficients",`List(Array.to_list(Array.map(fun n->`String(Z.to_string n))g.coefficients));
   "kind",`String(match g.kind with Counter->"counter"|Exclusive->"exclusive"|Conserved->"conserved"|Alias->"alias");
   "exact",`Bool g.exact;"total",`String(Z.to_string g.total)])r.groups));
 "duplicate_transitions_removed",`Int(Array.length r.transition_representative-
   (Array.to_list r.transition_representative |> List.sort_uniq Int.compare |> List.length))]
