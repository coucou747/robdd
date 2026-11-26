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
   if compact && (config.temporaries="shared" || not(Config.fits Config.C68mt (Z.add state dedicated))) then
     let shared=Array.fold_left(fun maximum fields->
       Z.max maximum (List.fold_left(fun n group->Z.add n widths_z.(group))Z.zero fields)
     )Z.zero affected in
     Z.lt shared dedicated,shared
   else false,dedicated in
 let required=Z.add state temporary in
 {state;temporary;required;assignments;widths=widths_z;affected;compact;copied;shared_temporaries}

(* List fields by increasing bit significance. The ROBDD visits the
   resulting variable indices in reverse, so high bits are tested first. *)
let bit_order plan =
 let widths=Array.map Z.to_int plan.widths in
 let columns=Array.make (Array.fold_left max 0 widths) [] in
 for group=Array.length widths-1 downto 0 do
   for bit=0 to widths.(group)-1 do
     columns.(bit)<-(group,bit)::columns.(bit)
   done
 done;
 Array.to_list columns |> List.concat

(* Shared frames preserve the chosen state order and insert a scratch
   bit next to each touched state bit. *)
let frame ?interleaved plan ~changed =
 let offset=ref 0 in
 let copied=if plan.shared_temporaries then begin
   let mask=Array.make(Array.length plan.widths)false in
   List.iter(fun group->mask.(group)<-true)changed;
   mask
 end else plan.copied in
 let source=Array.map(fun width->Array.make (Z.to_int width) 0)plan.widths in
 let target=Array.map(fun bits->Array.make (Array.length bits) 0)source in
 let assign group bit =
   source.(group).(bit)<- !offset;
   let next=if copied.(group) then !offset+1 else !offset in
   target.(group).(bit)<-next;
   offset:=next+1 in
 (match interleaved with
  | Some positions->List.iter(fun (group,bit)->assign group bit)positions
  | None->Array.iteri(fun group bits->
      for bit=0 to Array.length bits-1 do assign group bit done)source);
 {source;target}

let reduce ?(check=(fun()->())) ?floor_bounds net config =
 let original=Reduction.analyze ~check ?floor_bounds net config in
 let required=lazy((make ~check net config original).required) in
 Reduction.optimize_guards ~check ~thresholds:(Reduction.guard_thresholds net original)
   ~accept:(fun candidate->Z.leq (make ~check net config candidate).required (Lazy.force required))
   net config original

let to_json plan =`Assoc["state_variables",`String(Z.to_string plan.state);
 "temporary_variables",`String(Z.to_string plan.temporary);
 "required_variables",`String(Z.to_string plan.required);"compact",`Bool plan.compact;
 "shared_temporaries",`Bool plan.shared_temporaries]
