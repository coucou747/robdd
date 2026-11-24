(* Structural reductions with exact certificates and bounded discovery. *)
type kind = Counter | Exclusive
type group = { places:int array; coefficients:Z.t array; kind:kind; exact:bool; total:Z.t }
type counter = { step:Z.t; residue:Z.t }
type t = { groups:group array;
           equations:(int * Petri_reduction.Equations.affine) list;
           residual:Petri_reduction.Equations.affine list; constants:Z.t option array; bounds:Z.t array; counters:counter array;
           certified:bool array; invariant_bounds:bool array; initial_floor:bool array;
           transition_representative:int array; disabled_transitions:bool array;
           invariant_rank:int; positive_invariant_search_complete:bool;
           before:Z.t; after:Z.t; tightened:int; certificates:int; searched:int; truncated:bool }
let width encoding bound =
 if Z.equal bound Z.zero then Z.zero else
 if encoding="one-hot" then Z.succ bound else Z.of_int(Z.numbits bound)
let counter_at_most counter limit=Z.fdiv (Z.sub limit counter.residue) counter.step
let counter_bound counter bound=Z.max Z.zero (counter_at_most counter bound)
let counter_value counter tokens=Z.divexact (Z.sub tokens counter.residue) counter.step
let counter_delta counter delta=Z.divexact delta counter.step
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
 let invariant_limits=Array.copy constants in
 let certify_bound ?(invariant=false) i limit =
   if invariant then invariant_limits.(i)<-Some(match invariant_limits.(i) with None->limit | Some b->Z.min b limit);
   bounds.(i)<-(if known.(i) || config.bounds="uniform" then Z.min bounds.(i) limit else limit);
   known.(i)<-true in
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
     let valid,exact=prove net ids in
     if valid then begin
       incr certificates;
       let total=sum net ids (fun i->net.places.(i).initial) in
       Array.iter(fun i->certify_bound ~invariant:exact i total;
         if Z.equal total Z.zero then constants.(i)<-Some Z.zero)ids;
       candidates:=(ids,total,exact)::!candidates
     end
   end in
 let invariants=structural.invariants in
 Array.iter(fun vector->
   check();
   let total=Array.fold_left Z.add Z.zero (Array.mapi(fun i c->Z.mul c net.places.(i).initial)vector) in
   Array.iteri(fun i c->if Z.sign c>0 then begin
     certify_bound ~invariant:true i (Z.div total c);
     if Z.sign total=0 then constants.(i)<-Some Z.zero
   end)vector;
   if Array.for_all(fun c->Z.equal c Z.zero || Z.equal c Z.one)vector then
     add(Array.to_list(Array.mapi(fun i c->i,c)vector)|>List.filter_map(fun(i,c)->if Z.equal c Z.one then Some i else None))
   else incr certificates
 ) invariants.nonnegative;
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
 let aliases=List.map(fun (id,representative)->
   Petri.place_index net id,Petri.place_index net representative
 ) structural.property_mapping.place_aliases in
 let alias_groups=Hashtbl.create 16 in
 List.iter(fun (member,rep)->
   Hashtbl.replace alias_groups rep (member::Option.value ~default:[rep](Hashtbl.find_opt alias_groups rep))
 ) aliases;
 Hashtbl.iter(fun _ ids->
   let limit=List.fold_left(fun limit i->if not known.(i) then limit else
     Some(match limit with None->bounds.(i) | Some b->Z.min b bounds.(i)))None ids in
   Option.iter(fun b->List.iter(fun i->certify_bound i b)ids)limit
 )alias_groups;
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
 let exact_vectors=Hashtbl.create (Array.length invariants.nonnegative) in
 Array.iter(fun vector->Hashtbl.add exact_vectors vector ())invariants.nonnegative;
 let exact_sums=List.filter_map(fun (ids,_,exact)->
   if not exact then None else begin
     let vector=Array.make n Z.zero in
     Array.iter(fun i->vector.(i)<-Z.one)ids;
     if Hashtbl.mem exact_vectors vector then None else Some vector
   end) !candidates in
 let alias_vectors=List.map(fun (i,j)->
   let vector=Array.make n Z.zero in
   vector.(i)<-Z.one;vector.(j)<-Z.minus_one;vector)aliases in
 let consumption=Array.make n 0 in
 Array.iter(fun (tr:Petri.transition)->
   Array.iteri(fun i pre->if Z.sign pre>0 then consumption.(i)<-consumption.(i)+1)tr.pre
 )net.transitions;
 let columns=List.init n Fun.id |> List.filter(fun i->not used.(i))
   |> List.sort(fun i j->
     let width=Z.compare(cost j)(cost i) in
     if width<>0 then width else
     let reads=Int.compare consumption.(i) consumption.(j) in
     if reads<>0 then reads else Int.compare i j) in
 let initial=Petri.initial net in
 let disabled_transitions=Array.map(fun (tr:Petri.transition)->
   Array.exists Fun.id (Array.mapi(fun i fixed->match fixed with
     | None->false | Some tokens->Z.gt tr.pre.(i) tokens)constants)
 )net.transitions in
 let deltas=Array.to_list(Array.mapi(fun i (tr:Petri.transition)->
   if disabled_transitions.(i) then None else
     Some(Array.mapi(fun p pre->Z.sub tr.post.(p) pre)tr.pre))net.transitions)
   |> List.filter_map Fun.id in
 let module E=Petri_reduction.Equations in
 let verify pivot equation=E.verify ~initial ~deltas pivot equation in
 Array.iteri(fun i fixed->Option.iter(fun v->
   if not(verify (Some i) E.{constant=Q.of_bigint v;terms=[]}) then
     Status.fail Internal_error "invalid constant place certificate")fixed)constants;
 let vectors=Array.of_list(alias_vectors @ exact_sums @ Array.to_list invariants.nonnegative) in
 let equations,residual=E.eliminate ~check ~initial ~constants ~columns vectors in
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
 Array.iteri(fun i (tr:Petri.transition)->match List.assoc_opt tr.id structural.Petri_reduction.Engine.property_mapping.Petri_reduction.Properties.transition_aliases with
   | None->() | Some representative->transition_representative.(i)<-Hashtbl.find transition_index representative
 )net.transitions;
 let invariant_bounds=Array.mapi(fun i bound->
   match constants.(i),invariant_limits.(i) with
   | Some v, _ | None, Some v -> Z.leq v bound
   | None, None -> false)bounds in
 {groups;equations;residual;constants;bounds;counters;certified=known;invariant_bounds;initial_floor;transition_representative;disabled_transitions;
  invariant_rank=Array.length invariants.basis;
  positive_invariant_search_complete=invariants.nonnegative_complete;
  before=Z.mul (Z.of_int(2*n)) (let maximum=Array.fold_left Z.max config.bound bounds in if config.encoding="one-hot" then Z.succ maximum else Z.of_int(max 1(Z.numbits maximum)));
  after;tightened=Array.fold_left(fun n b->if Z.lt b config.bound then n+1 else n)0 bounds;certificates= !certificates;searched= !searched;truncated= !truncated}
let to_json ?required ?(capacity=256) net r =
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
 "certificates",`Int r.certificates;"discovery_seeds",`Int r.searched;"discovery_truncated",`Bool r.truncated;
 "p_invariant_rank",`Int r.invariant_rank;"positive_p_invariant_search_complete",`Bool r.positive_invariant_search_complete;
 "bounds",`List(Array.to_list(Array.mapi(fun i b->
   `Assoc["place",place i;"bound",`String(Z.to_string b);"certificate",`Bool r.certified.(i);
          "initial_floor",`Bool r.initial_floor.(i);"step",`String(Z.to_string r.counters.(i).step);
          "residue",`String(Z.to_string r.counters.(i).residue)])r.bounds));
 "reconstructions",`List(List.map(fun(i,eq)->`Assoc(("place",place i)::expression eq))r.equations);
 "residual_equations",`List(List.map(fun eq->`Assoc(expression eq))r.residual);
 "groups",`List(Array.to_list(Array.map(fun g->`Assoc["places",ids g;
   "coefficients",`List(Array.to_list(Array.map(fun n->`String(Z.to_string n))g.coefficients));
   "kind",`String(match g.kind with Counter->"counter"|Exclusive->"exclusive");
   "exact",`Bool g.exact;"total",`String(Z.to_string g.total)])r.groups));
 "duplicate_transitions_removed",`Int(Array.length r.transition_representative-
   (Array.to_list r.transition_representative |> List.sort_uniq Int.compare |> List.length))]
