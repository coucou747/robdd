(* Plan native variables without allocating a BDD. Simple assignments discard
   old values only when a unique new value follows from guard + overflow check. *)
type assignment = Code of Z.t | Values of (int * Z.t) list
type t = { state_bits:int; temporary_bits:int; state:Z.t; temporary:Z.t; required:Z.t;
           assignments:assignment option array array; copied:bool array;
           widths:int array; compact:bool }
let group_width config reduction g =
 match g.Reduction.kind with
 | Reduction.Exclusive->Z.of_int(Z.numbits(Z.of_int(Array.length g.places-(if g.exact then 1 else 0))))
 | Reduction.Counter->Reduction.width config.Config.encoding reduction.Reduction.bounds.(g.places.(0))
 | Reduction.Alias->Reduction.width config.Config.encoding reduction.Reduction.bounds.(g.places.(0))
 | Reduction.Conserved->Array.fold_left(fun n i->if i=g.places.(0) then n else Z.add n(Reduction.width config.encoding reduction.bounds.(i)))Z.zero g.places
let changed tr g=Array.exists(fun i->not(Z.equal tr.Petri.pre.(i)tr.post.(i)))g.Reduction.places
let assignment reduction tr g =
 if not(changed tr g) then Some(Values[]) else
 match g.Reduction.kind with
 | Reduction.Exclusive->
   let target=Array.find_index(fun i->Z.gt tr.Petri.post.(i)tr.pre.(i))g.places in
   (match target with Some slot->Some(Code(Z.of_int(slot+(if g.exact then 0 else 1))))
    | None->Some(Code Z.zero))
 | Reduction.Counter | Reduction.Conserved | Reduction.Alias->
   let result=ref [] and simple=ref true in
   Array.iteri(fun index i->if g.kind<>Reduction.Conserved || index<>0 then begin
     let delta=Z.sub tr.Petri.post.(i)tr.pre.(i) in
     if not(Z.equal delta Z.zero) then begin
       let lower=tr.Petri.pre.(i) and upper=Z.min reduction.Reduction.bounds.(i)(Z.sub reduction.bounds.(i)delta) in
       if Z.geq lower upper then result:=(i,Z.max Z.zero(Z.add lower delta))::!result else simple:=false
     end
   end)g.places;
   if !simple then Some(Values !result) else None
let make ?(check=(fun()->())) net config reduction =
 let groups=reduction.Reduction.groups in
 let compact=config.Config.representation="auto" && config.relation="local" in
 let assignments=Array.map(fun tr->check();Array.map(assignment reduction tr)groups)net.Petri.transitions in
 let copied=Array.make(Array.length groups)(not compact) in
 if compact then Array.iteri(fun t row->
   if Array.exists Option.is_none row then Array.iteri(fun g _->
     if changed net.transitions.(t)groups.(g) then copied.(g)<-true)row)assignments;
 let widths_z=Array.map(group_width config reduction)groups in
 let state=Array.fold_left Z.add Z.zero widths_z in
 let temporary=Array.fold_left Z.add Z.zero(Array.mapi(fun g width->if copied.(g) then width else Z.zero)widths_z) in
 let required=Z.add state temporary in
 (* Widths are converted only when the full plan fits the native capacity. *)
 let fits=Z.leq required(Z.of_int 256) in
 {state;temporary;state_bits=(if fits then Z.to_int state else 0);temporary_bits=(if fits then Z.to_int temporary else 0);
  required;assignments;copied;widths=Array.map(fun z->if fits then Z.to_int z else 0)widths_z;compact}
let to_json plan =`Assoc["state_variables",`String(Z.to_string plan.state);
 "temporary_variables",`String(Z.to_string plan.temporary);
 "required_variables",`String(Z.to_string plan.required);"compact",`Bool plan.compact]
