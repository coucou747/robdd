(* Plan native variables without allocating a BDD. Simple assignments discard
   old values only when a unique new value follows from guard + overflow check. *)
type assignment = Code of Z.t | Values of (int * Z.t) list
type frame = { source:int array array; target:int array array }
type reservation = { slots:int array array; scratch:bool array; span:int }
type t = { state:Z.t; temporary:Z.t; required:Z.t;
           assignments:(int * assignment option) list array; widths:Z.t array;
           affected:int list array; compact:bool; copied:bool array; shared_temporaries:bool;
           union_width:int;
           positions:(int * int) list option;
           reservation:reservation option;
           ordering:Transition_order.report option }
let group_width config (reduction:Reduction.t) g =
 match g.Reduction.kind with
 | Reduction.Exclusive->Z.of_int(Z.numbits(Z.of_int(Array.length g.places-(if g.exact then 1 else 0))))
 | Reduction.Counter->
   let i=g.places.(0) in
   Reduction.width config.Config.encoding (Reduction.counter_bound (Reduction.counters reduction).(i) (Reduction.bounds reduction).(i))

let assignment reduction tr g =
 match g.Reduction.kind with
 | Reduction.Exclusive->
   let target=Array.find_index(fun i->Z.sign(Petri.delta tr i)>0)g.places in
   (match target with Some slot->Some(Code(Z.of_int(slot+(if g.exact then 0 else 1))))
    | None->Some(Code Z.zero))
 | Reduction.Counter->
   let i=g.places.(0) in
   let counter=(Reduction.counters reduction).(i) in
   let delta=Reduction.counter_delta counter (Petri.delta tr i) in
   let bound=Reduction.counter_bound counter (Reduction.bounds reduction).(i) in
   let lower=Z.max Z.zero (Z.cdiv (Z.sub (Petri.pre tr i) counter.residue) counter.step) in
   let upper=Z.min bound (Z.sub bound delta) in
   if Z.geq lower upper then Some(Values[i,Z.max Z.zero(Z.add lower delta)]) else None

let groups_by_place places (groups:Reduction.group array) =
 let index=Array.make places (-1) in
 Array.iteri(fun gi group->Array.iter(fun place->index.(place)<-gi)group.Reduction.places)groups;
 index

let relational_groups assignments =
 List.filter_map(fun (group,value)->if Option.is_none value then Some group else None)assignments

let make ?(check=(fun()->())) net config reduction =
 let groups=Reduction.groups reduction in
 let compact=config.Config.representation="auto" && Config.local_relation config in
 let group_of_place=groups_by_place (Array.length net.Petri.places) groups in
 let size=Array.length net.transitions in
 let workers=if size>=4096 then config.workers else 1 in
 let affected=Array.make size [] and assignments=Array.make size [] in
 Mcc_domains.iter ~workers size (fun t->
   check();
   let tr=net.transitions.(t) in
   let changed=List.filter_map(fun (i,_)->let g=group_of_place.(i) in if g<0 then None else Some g)tr.delta
     |> List.sort_uniq Int.compare in
   affected.(t)<-changed;
   if compact && not (Reduction.disabled_transitions reduction).(t) then
     assignments.(t)<-List.map(fun gi->gi,assignment reduction tr groups.(gi))changed);
 let widths_z=Array.map(group_width config reduction)groups in
 let state=Array.fold_left Z.add Z.zero widths_z in
 let copied=Array.make(Array.length groups)(not compact) in
 let relational_events=ref 0 and shared=ref Z.zero in
 Array.iter(fun row->match relational_groups row with
   | []->()
   | changed->
     incr relational_events;
     let width=List.fold_left(fun n group->copied.(group)<-true;Z.add n widths_z.(group))Z.zero changed in
     shared:=Z.max !shared width)assignments;
 let dedicated=Array.fold_left Z.add Z.zero
   (Array.mapi(fun group width->if copied.(group) then width else Z.zero)widths_z) in
 (* Each shared relation may retain maps for the entire state. Above the
    native limit, fixed slots avoid a transition-by-state mapping matrix. *)
 let mapping_budget=Z.of_int 1_000_000 in
 let shared_fits=Config.fits Config.C68mt (Z.add state !shared)
   || Z.leq (Z.mul state (Z.of_int !relational_events)) mapping_budget in
 let shared_temporaries,temporary=
   if compact && shared_fits && (config.temporaries="shared" || not(Config.fits Config.C68mt (Z.add state dedicated))) then
     Z.lt !shared dedicated,!shared
   else false,dedicated in
 let union_width=
   if not(Config.compact_same_write config) then 0 else
   let previous=Hashtbl.create 32 in
   Array.fold_left(fun width row->
     if row=[] || relational_groups row<>[] then width else
     let fields=List.map fst row in
     let bits=List.fold_left(fun n g->Z.add n widths_z.(g))Z.zero fields in
     if Z.gt bits (Z.of_int 16) then width else
     match Hashtbl.find_opt previous fields with
     | None->Hashtbl.add previous fields row;width
     | Some other->if other=row then width else max width (Z.to_int bits))0 assignments in
 let temporary=Z.add temporary (Z.of_int union_width) in
 let required=Z.add state temporary in
 {state;temporary;required;assignments;widths=widths_z;affected;compact;copied;shared_temporaries;
  union_width;positions=None;reservation=None;ordering=None}

(* List fields by increasing bit significance. The ROBDD visits the
   resulting variable indices in reverse, so high bits are tested first. *)
let bit_order plan =
 let widths=Array.map Z.to_int plan.widths in
 Transition_order.bit_interleave widths (Array.init (Array.length widths) Fun.id)

let contiguous_positions plan =
 Array.to_list(Array.mapi(fun group width->
   List.init (Z.to_int width)(fun bit->group,bit))plan.widths)
 |> List.concat

(* Count the ordinary ROBDD nodes of the conjunction of independent binary
   field bounds for a high-to-low variable traversal. After a prefix, a
   field can have two distinct nonempty residuals: unrestricted, or equal
   to the prefix of its bound with a still restricted suffix. Independent
   fields multiply these possibilities. This excludes affine equations
   and native packed truth-table leaves. *)
let bound_domain_nodes reduction plan positions =
 let bounds=Array.map(fun (group:Reduction.group)->match group.kind with
   | Exclusive->Z.of_int(Array.length group.places-(if group.exact then 1 else 0))
   | Counter->
     let p=group.places.(0) in
     Reduction.counter_bound (Reduction.counters reduction).(p) (Reduction.bounds reduction).(p))
   (Reduction.groups reduction) in
 let remaining=Array.map Z.to_int plan.widths in
 let restricted group =
   let width=remaining.(group) in
   let mask=Z.pred(Z.shift_left Z.one width) in
   not(Z.equal (Z.logand bounds.(group) mask) mask) in
 let two group =
   Z.sign(Z.shift_right bounds.(group) remaining.(group))>0 && restricted group in
 let active=ref 0 and nodes=ref Z.zero in
 List.iter(fun (group,bit)->
   assert(remaining.(group)=bit+1);
   if two group then decr active;
   if restricted group then nodes:=Z.add !nodes (Z.shift_left Z.one !active);
   remaining.(group)<-bit;
   if two group then incr active
 )(List.rev positions);
 !nodes

let dedicated_temporary plan =
 Z.add (Z.of_int plan.union_width)
   (Array.fold_left Z.add Z.zero
     (Array.mapi(fun i width->if plan.copied.(i) then width else Z.zero)plan.widths))

let with_reservation plan reservation =
 let required=Z.add (Z.of_int reservation.span) (Z.of_int plan.union_width) in
 if Z.gt required Config.symbolic_variable_limit ||
    not(Array.for_all Fun.id (Array.mapi(fun group width->
      Z.leq width (Z.of_int(Array.length reservation.slots.(group))) &&
      (not plan.copied.(group) || reservation.scratch.(group)))plan.widths))
 then None else
 let positions=Array.to_list(Array.mapi(fun group width->
   List.init (Z.to_int width)(fun bit->reservation.slots.(group).(bit),group,bit))plan.widths)
   |> List.concat |> List.sort compare |> List.map(fun (_,group,bit)->group,bit) in
 Some {plan with reservation=Some reservation;positions=Some positions;
   shared_temporaries=false;temporary=dedicated_temporary plan;required}

let reservation_extra reduction group =
 match (Reduction.groups reduction).(group) with
 | {Reduction.kind=Counter;places;_} when not (Reduction.invariant_bounds reduction).(places.(0))->2
 | _->0

(* Reserve inactive high bits only for adaptive counters. Each counter also
   has adjacent scratch slots, regardless of whether its current updates
   require a relation. These holes do not belong to the state support. *)
let reserve_indices ~check reduction plan positions =
 let widths=Array.map Z.to_int plan.widths in
 let extras=Array.mapi(fun group _->reservation_extra reduction group)widths in
 if not plan.compact || Array.for_all ((=) 0) extras then None else
 let scratch=Array.map(fun g->g.Reduction.kind=Reduction.Counter)(Reduction.groups reduction) in
 let slots=Array.mapi(fun group width->Array.make (width+extras.(group)) (-1))widths in
 let span=ref 0 in
 let assign group bit =
   check();
   slots.(group).(bit)<- !span;
   span:= !span+(if scratch.(group) then 2 else 1) in
 let remaining=Array.copy widths in
 let append group =
   for bit=widths.(group) to Array.length slots.(group)-1 do assign group bit done in
 List.iter(fun (group,bit)->
   assign group bit;
   remaining.(group)<-remaining.(group)-1;
   if remaining.(group)=0 then append group)positions;
 Array.iteri(fun group width->if width=0 then append group)widths;
 with_reservation plan {slots;scratch;span= !span}

(* Keep every existing coordinate, even when a counter outgrows its reserved
   slots. Additional capacity is appended so old indices remain stable. *)
let extend_reservation ~check reduction plan reservation old_to_new =
 let slots=Array.make (Array.length plan.widths) [||] in
 let scratch=Array.make (Array.length plan.widths) false in
 let span=ref reservation.span in
 Array.iteri(fun old group->
   check();
   let previous=reservation.slots.(old) in
   let width=Z.to_int plan.widths.(group) in
   scratch.(group)<-reservation.scratch.(old);
   let allocate ()=
     let index= !span in
     span:=index+(if scratch.(group) then 2 else 1);
     index in
   slots.(group)<-if width<=Array.length previous then previous else
     Array.append previous (Array.init (width-Array.length previous+reservation_extra reduction group)
       (fun _->allocate())))old_to_new;
 with_reservation plan {slots;scratch;span= !span}

(* Shared frames preserve the chosen state order and insert a scratch
   bit next to each touched state bit. *)
let frame ?interleaved plan ~changed =
 match plan.reservation with
 | Some reservation->
   let source=Array.mapi(fun group width->
     Array.sub reservation.slots.(group) 0 (Z.to_int width))plan.widths in
   let target=Array.mapi(fun group bits->
     Array.map(fun v->if plan.copied.(group) then v+1 else v)bits)source in
   {source;target}
 | None->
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

let reduce ?(check=(fun()->())) ?(prefer_local_guards=false) ?floor_bounds ?certified_bounds ?certified_sums
    ?marking_certificates net config =
 let original=Reduction.analyze ~check ?floor_bounds ?certified_bounds ?certified_sums ?marking_certificates net config in
 let required=lazy((make ~check net config original).required) in
 let reduced=Reduction.optimize_guards ~check ~thresholds:(Reduction.guard_thresholds net original)
   ~accept:(fun candidate->Z.leq (make ~check net config candidate).required (Lazy.force required))
   net config original in
 if prefer_local_guards then
   let baseline=lazy((make ~check net config reduced).required) in
   let dense_domain=List.mem config.Config.exam ["LTLCardinality";"LTLFireability"] &&
     List.exists(fun (_,eq)->Reduction.dense_domain_equation eq)(Reduction.equations reduced) in
   let phased_domain=dense_domain && Option.is_some(Phase_domain.detect ~check net reduced) in
   let allow_wider_domain=dense_domain && not phased_domain in
   (* With a certified phase universe, a dense conservation equation is
      already implicit in the state encoding. Materializing its eliminated
      counter increases the reachable BDD and changes all transition
      supports. A larger native coordinate capacity is no reason to do so. *)
   let protected_places=if phased_domain && not config.diagnostics then
     Reduction.equations reduced |> List.filter_map(fun (place,eq)->
       if Reduction.dense_domain_equation eq then Some place else None)
     else [] in
   (* Keep the conservation equation on native layouts for unit moves.
      Materializing its eliminated place loses the exact sum in the layout. *)
   let compact_transfers=List.mem config.Config.exam
     ["CTLCardinality";"CTLFireability";"ReachabilityCardinality"] &&
     Reduction.equations reduced<>[] && Config.fits Config.C68mt (Lazy.force baseline) &&
     Option.is_some(Petri.connected_unit_transfers ~check net) in
   if compact_transfers then reduced else
   Reduction.retain_guard_places ~check ~accept:(fun ~critical candidate->
     let before=Lazy.force baseline and after=(make ~check net config candidate).required in
     let limit=if Config.fits Config.C68mt before && not allow_wider_domain then Z.of_int(Config.variable_capacity Config.C68mt)
       else Config.symbolic_variable_limit in
     (* A hot affine guard can justify switching Table to dedicated
        temporaries. Keep the existing limit on native layouts. *)
     let extra=if critical && not(Config.fits Config.C68mt before) then 64 else 32 in
     List.for_all(fun place->List.mem_assoc place (Reduction.equations candidate))protected_places
     && Z.leq after limit && Z.leq after (Z.add before (Z.of_int extra)))net config reduced
 else reduced

let to_json plan =`Assoc(["state_variables",`String(Z.to_string plan.state);
 "temporary_variables",`String(Z.to_string plan.temporary);
 "required_variables",`String(Z.to_string plan.required);"compact",`Bool plan.compact;
 "shared_temporaries",`Bool plan.shared_temporaries] @
 (match plan.reservation with None->[] | Some _->
   ["stable_state_indices",`Bool true;
    "reserved_variables",`String(Z.to_string(Z.sub plan.required (Z.add plan.state plan.temporary)))]) @
 (match plan.positions with None->[] | Some positions->
   ["contiguous_group_codes",`Bool(positions=contiguous_positions plan)]) @
 (match plan.ordering with None->[] | Some report->["variable_order",Transition_order.report_json report]))
