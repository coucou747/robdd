(* Structural reductions. All arithmetic certificates are rechecked on the
   original incidence matrix; discovery is a bounded heuristic, never a proof. *)
type kind = Counter | Exclusive | Conserved
type group = { places:int array; kind:kind; exact:bool; total:Z.t }
type t = { groups:group array; constants:Z.t option array; bounds:Z.t array; certified:bool array; initial_floor:bool array;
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
 let floor_bounds=match floor_bounds with
  | None->Array.make n config.Config.bound
  | Some bounds when Array.length bounds=n->bounds
  | Some _->invalid_arg "Reduction.analyze: floor bounds length mismatch" in
 let constants=Array.init n(fun i->if Array.for_all(fun (tr:Petri.transition)->Z.equal tr.pre.(i) tr.post.(i))net.transitions
   then Some net.places.(i).initial else None) in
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
 let cost ids=Array.fold_left(fun n i->Z.add n (if constants.(i)<>None then Z.zero else width config.encoding bounds.(i)))Z.zero ids in
 let options=List.filter_map(fun (ids,total,exact)->
   let removed=Array.fold_left(fun n i->match constants.(i) with None->n | Some v->Z.add n v)Z.zero ids in
   let ids=Array.of_list(Array.to_list ids |> List.filter(fun i->constants.(i)=None)) in
   let total=Z.sub total removed in
   if Array.length ids<2 then None else
   if Z.leq total Z.one then
     let bits=Z.of_int(Z.numbits(Z.of_int(Array.length ids-(if exact then 1 else 0)))) in
     Some({places=ids;kind=Exclusive;exact;total},Z.sub (cost ids)bits)
   else if exact then begin
     (* Eliminate the widest place; reconstruct it from the conserved sum. *)
     Array.sort(fun a b->let c=Z.compare (width config.encoding bounds.(b)) (width config.encoding bounds.(a)) in if c=0 then Int.compare a b else c)ids;
     Some({places=ids;kind=Conserved;exact=true;total},width config.encoding bounds.(ids.(0)))
   end else None)!candidates in
 let options=List.sort(fun (a,sa)(b,sb)->let c=Z.compare sb sa in if c=0 then compare a.places b.places else c)options in
 let used=Array.init n(fun i->constants.(i)<>None) and groups=ref [] in
 List.iter(fun (g,saving)->if Z.sign saving>0 && Array.for_all(fun i->not used.(i))g.places then
   (groups:=g::!groups;Array.iter(fun i->used.(i)<-true)g.places))options;
 Array.iteri(fun i taken->if not taken then groups:={places=[|i|];kind=Counter;exact=false;total=bounds.(i)}::!groups)used;
 let groups=Array.of_list(List.sort(fun a b->Int.compare (Array.fold_left min max_int a.places) (Array.fold_left min max_int b.places)) !groups) in
 let after=Array.fold_left(fun acc g->let bits=match g.kind with
   | Counter->width config.encoding bounds.(g.places.(0))
   | Exclusive->Z.of_int(Z.numbits(Z.of_int(Array.length g.places-(if g.exact then 1 else 0))))
   | Conserved->Array.fold_left(fun acc i->if i=g.places.(0) then acc else Z.add acc (width config.encoding bounds.(i)))Z.zero g.places in
   Z.add acc (Z.mul (Z.of_int 2)bits))Z.zero groups in
 let initial_floor=Array.init n(fun i->config.bounds<>"uniform" && not known.(i) && Z.gt net.places.(i).initial config.bound) in
 {groups;constants;bounds;certified=known;initial_floor;before=Z.mul (Z.of_int(2*n)) (let maximum=Array.fold_left Z.max config.bound bounds in if config.encoding="one-hot" then Z.succ maximum else Z.of_int(max 1(Z.numbits maximum)));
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
 "bounds",`List(Array.to_list(Array.mapi(fun i b->`Assoc["place",`String net.places.(i).id;"bound",`String(Z.to_string b);"certificate",`Bool r.certified.(i);"initial_floor",`Bool r.initial_floor.(i)])r.bounds));
 "groups",`List(Array.to_list(Array.map(fun g->`Assoc["places",ids g;"kind",`String(match g.kind with Counter->"counter"|Exclusive->"exclusive"|Conserved->"conserved");"exact",`Bool g.exact;"total",`String(Z.to_string g.total)])r.groups))]
