(* Plan native variables without allocating a BDD. Simple assignments discard
   old values only when a unique new value follows from guard + overflow check. *)
type assignment = Code of Z.t | Values of (int * Z.t) list
type frame = { source:int array array; target:int array array }
type t = { state:Z.t; temporary:Z.t; required:Z.t;
           assignments:assignment option array array; widths:Z.t array;
           affected:int list array; compact:bool; copied:bool array; shared_temporaries:bool }
let group_width config (reduction:Reduction.t) g =
 match g.Reduction.kind with
 | Reduction.Exclusive->Z.of_int(Z.numbits(Z.of_int(Array.length g.places-(if g.exact then 1 else 0))))
 | Reduction.Counter->
   let i=g.places.(0) in
   Reduction.width config.Config.encoding (Reduction.counter_bound reduction.counters.(i) reduction.bounds.(i))

let changed tr g=Array.exists(fun i->not(Z.equal tr.Petri.pre.(i)tr.post.(i)))g.Reduction.places
let affected_groups groups tr=
 Array.to_list(Array.mapi(fun i group->if changed tr group then Some i else None)groups)
 |> List.filter_map Fun.id

let assignment reduction tr g =
 if not(changed tr g) then Some(Values[]) else
 match g.Reduction.kind with
 | Reduction.Exclusive->
   let target=Array.find_index(fun i->Z.gt tr.Petri.post.(i)tr.pre.(i))g.places in
   (match target with Some slot->Some(Code(Z.of_int(slot+(if g.exact then 0 else 1))))
    | None->Some(Code Z.zero))
 | Reduction.Counter->
   let i=g.places.(0) in
   let counter=reduction.Reduction.counters.(i) in
   let delta=Reduction.counter_delta counter (Z.sub tr.Petri.post.(i) tr.pre.(i)) in
   let bound=Reduction.counter_bound counter reduction.bounds.(i) in
   let lower=Z.max Z.zero (Z.cdiv (Z.sub tr.pre.(i) counter.residue) counter.step) in
   let upper=Z.min bound (Z.sub bound delta) in
   if Z.geq lower upper then Some(Values[i,Z.max Z.zero(Z.add lower delta)]) else None

let make ?(check=(fun()->())) net config reduction =
 let groups=reduction.Reduction.groups in
 let compact=config.Config.representation="auto" && config.relation="local" in
 let assignments=Array.map(fun tr->check();Array.map(assignment reduction tr)groups)net.Petri.transitions in
 let affected=Array.mapi(fun t row->
   if compact && not reduction.Reduction.disabled_transitions.(t) && Array.exists Option.is_none row then
     affected_groups groups net.transitions.(t)
   else []
 )assignments in
 let widths_z=Array.map(group_width config reduction)groups in
 let state=Array.fold_left Z.add Z.zero widths_z in
 let copied=Array.make(Array.length groups)(not compact) in
 Array.iter(List.iter(fun group->copied.(group)<-true))affected;
 let dedicated=Array.fold_left Z.add Z.zero
   (Array.mapi(fun group width->if copied.(group) then width else Z.zero)widths_z) in
 let shared_temporaries,temporary=
   if compact && (config.temporaries="shared" || not(Config.fits config (Z.add state dedicated))) then
     let shared=Array.fold_left(fun maximum fields->
       Z.max maximum (List.fold_left(fun n group->Z.add n widths_z.(group))Z.zero fields)
     )Z.zero affected in
     Z.lt shared dedicated,shared
   else false,dedicated in
 let required=Z.add state temporary in
 {state;temporary;required;assignments;widths=widths_z;affected;compact;copied;shared_temporaries}

(* Shared frames number state bits in the same relative order. Each touched
   bit gets an adjacent scratch bit in this event's numbering. *)
let frame plan ~changed =
 let offset=ref 0 in
 let copied=if plan.shared_temporaries then begin
   let mask=Array.make(Array.length plan.widths)false in
   List.iter(fun group->mask.(group)<-true)changed;
   mask
 end else plan.copied in
 let pairs=Array.mapi(fun group width->
   Array.init(Z.to_int width)(fun _->
     let source= !offset in
     let target=if copied.(group) then source+1 else source in
     offset:=target+1;
     source,target)
 )plan.widths in
 {source=Array.map(Array.map fst)pairs;target=Array.map(Array.map snd)pairs}
let to_json plan =`Assoc["state_variables",`String(Z.to_string plan.state);
 "temporary_variables",`String(Z.to_string plan.temporary);
 "required_variables",`String(Z.to_string plan.required);"compact",`Bool plan.compact;
 "shared_temporaries",`Bool plan.shared_temporaries]
