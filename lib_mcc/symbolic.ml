module V = struct
  type t=int
  let compare a b=Int.compare b a
  let equal=Int.equal
  let index x=x
  let pp=Format.pp_print_int
end
type legacy_layout = {
  compressed:bool; bounds:Z.t array; groups:int array list;
  width_z:int array -> Z.t; legacy_required:Z.t;
  ordering:Transition_order.report option;
}

type marking_constraint =
  | At_most of Z.t * (int * Z.t) list
  | All of marking_constraint list
  | Any of marking_constraint list
  | Not of marking_constraint

type plan =
  | Legacy of legacy_layout
  | Reduced of Reduction.t * Layout.t * (string * float) list

type restart_key =
  | Counter_key of int * Z.t * Z.t
  | Exclusive_key of int list * bool
type restart_schema = {
  restart_fields:(restart_key * int array) array;
  restart_constants:Z.t option array;
  restart_bounds:Z.t array;
  restart_equations:(int * Petri_reduction.Equations.affine) list;
  restart_reservation:Layout.reservation option;
}

type 'a block_checkpoint = {
  transition_ids:string list;
  epoch:int;
  root:'a;
}

(* Watermarks were created in chronological order from a monotonically
   growing reachable set. For a regrouped block, the oldest watermark of
   all its original transitions is therefore a common processed subset. *)
let match_block_checkpoints groups checkpoints =
  let by_transition=Hashtbl.create 128 in
  List.iter(fun checkpoint->
    List.iter(fun id->
      match Hashtbl.find_opt by_transition id with
      | Some previous when previous.epoch>=checkpoint.epoch->()
      | _->Hashtbl.replace by_transition id checkpoint)checkpoint.transition_ids)checkpoints;
  Array.map(fun ids->
    match ids with
    | []->None
    | first::rest->
      List.fold_left(fun oldest id->
        match oldest,Hashtbl.find_opt by_transition id with
        | Some a,Some b->Some(if a.epoch<=b.epoch then a else b)
        | _->None)(Hashtbl.find_opt by_transition first)rest)groups

let state_positions (config:Config.t) (layout:Layout.t) =
  match layout.positions with
  | Some positions->positions
  | None when List.mem config.order ["bit-interleaved";"transition-interleaved"]->
    Layout.bit_order layout
  | None->Layout.contiguous_positions layout

let restart_schema (config:Config.t) = function
  | Reduced(reduction,layout,_) when config.encoding="binary" &&
      Z.leq layout.required Config.symbolic_variable_limit->
    let frame=Layout.frame ~interleaved:(state_positions config layout) layout ~changed:[] in
    let counters=Reduction.counters reduction in
    let fields=Array.mapi(fun i (group:Reduction.group)->
      let key=match group.kind with
        | Reduction.Counter->
          let p=group.places.(0) in
          Counter_key(p,counters.(p).step,counters.(p).residue)
        | Reduction.Exclusive->Exclusive_key(Array.to_list group.places,group.exact) in
      key,frame.source.(i))(Reduction.groups reduction) in
    Some {restart_fields=fields;restart_constants=Reduction.constants reduction;
      restart_bounds=Array.copy (Reduction.bounds reduction);
      restart_equations=List.sort compare (Reduction.equations reduction);
      restart_reservation=layout.reservation}
  | _->None

(* A retained marking must have the same decoded fields, including the
   eliminated places. Only the width of stored binary counters may grow. *)
let restart_groups old_schema new_schema =
  let old=old_schema.restart_fields and next=new_schema.restart_fields in
  if Array.length old<>Array.length next ||
     old_schema.restart_constants<>new_schema.restart_constants ||
     old_schema.restart_equations<>new_schema.restart_equations then None
  else
    let indices=Hashtbl.create(Array.length next) in
    Array.iteri(fun i (key,_)->Hashtbl.add indices key i)next;
    let mapping=Array.map(fun (key,bits)->
      match Hashtbl.find_opt indices key with
      | Some i when Array.length bits<=Array.length(snd next.(i))->i
      | _-> -1)old in
    if Array.exists(fun i->i<0)mapping then None else Some mapping

let restart_checks_preserved old_schema new_schema =
  Option.is_some (restart_groups old_schema new_schema) &&
  Array.length old_schema.restart_bounds=Array.length new_schema.restart_bounds &&
  Array.for_all2 Z.leq old_schema.restart_bounds new_schema.restart_bounds

let restart_bits schema =
  Array.to_list(Array.mapi(fun group (_,bits)->
    Array.to_list(Array.mapi(fun bit variable->variable,group,bit)bits))schema.restart_fields)
  |> List.concat |> List.sort compare

let reserve_restart_plan ~check ?previous config plan =
  match plan,restart_schema config plan with
  | Reduced(reduction,layout,timings),Some next when layout.compact && config.Config.bounds="certified"->
    let reused=Option.bind previous(fun old->
      Option.bind old.restart_reservation(fun reservation->
        Option.bind (restart_groups old next)(fun mapping->
          Layout.extend_reservation ~check reduction layout reservation mapping))) in
    let layout=match reused with
      | Some layout->Some {layout with ordering=None}
      | None->Layout.reserve_indices ~check reduction layout (state_positions config layout) in
    Option.map(fun layout->Reduced(reduction,layout,timings))layout
  | _->None

let align_restart_plan ~check old_schema config plan =
  match plan,restart_schema config plan with
  | Reduced(reduction,layout,timings),Some next->
    Option.map(fun groups->
      let old=old_schema.restart_fields in
      let width group=Array.length(snd next.restart_fields.(groups.(group))) in
      let added group=
        let previous=Array.length(snd old.(group)) in
        List.init (width group-previous)(fun i->groups.(group),previous+i) in
      let last=Array.map(fun (_,bits)->Array.fold_left max (-1) bits)old in
      let positions=List.concat_map(fun (variable,group,bit)->
        check();
        (groups.(group),bit)::(if variable=last.(group) then added group else []))
        (restart_bits old_schema) in
      let positions=positions @ (Array.to_list(Array.mapi(fun group (_,bits)->
        if Array.length bits=0 then added group else [])old) |> List.concat) in
      let aligned={layout with positions=Some positions;ordering=None} in
      match aligned.reservation with
      | None->Some(Reduced(reduction,aligned,timings))
      | Some _->
        Option.map(fun reserved->Reduced(reduction,reserved,timings))
          (Layout.reserve_indices ~check reduction aligned positions)
    )(restart_groups old_schema next) |> Option.join
  | _->None

let restart_mapping old_schema next =
  Option.bind (restart_groups old_schema next) (fun groups->
    let mapping=List.map(fun (variable,group,bit)->
      variable,(snd next.restart_fields.(groups.(group))).(bit))(restart_bits old_schema) in
    let rec ordered previous = function
      | []->true
      | (_,v)::rest->v>previous && ordered v rest in
    if not(ordered (-1) mapping) then None else
      let zeros=Array.to_list(Array.mapi(fun group (_,bits)->
        let next_bits=snd next.restart_fields.(groups.(group)) in
        List.init (Array.length next_bits-Array.length bits)(fun i->next_bits.(Array.length bits+i)))
        old_schema.restart_fields) |> List.concat in
      Some(mapping,zeros))

let legacy_required layout = layout.legacy_required
let legacy_bounds layout = layout.bounds
let legacy_groups layout = layout.groups
let legacy_ordering layout = layout.ordering
let with_legacy_group_order layout groups = { layout with groups }

let ordering_place_support ?reduction place_count groups =
 let group_of_place=Array.make place_count (-1) in
 Array.iteri(fun group places->Array.iter(fun place->group_of_place.(place)<-group)places)groups;
 let place_support=Array.map(fun group->if group<0 then [] else [group])group_of_place in
 Option.iter(fun reduction->List.iter(fun (place,(equation:Petri_reduction.Equations.affine))->
   place_support.(place)<-List.concat_map(fun (stored,_)->place_support.(stored))equation.terms
 ) (Reduction.equations reduction))reduction;
 place_support

let transition_supports ?check ?reduction (net:Petri.t) groups =
 let place_support=ordering_place_support ?reduction (Array.length net.places) groups in
 let dependency=Dependency.make ?check ~net ~place_support ~place_variables:place_support () in
 Array.mapi(fun index _->
   match reduction with
   | Some reduction when (Reduction.disabled_transitions reduction).(index)
       || (Reduction.transition_representative reduction).(index)<>index -> []
   | _->(Dependency.transition dependency index).support
 )net.transitions

let transition_permutation ?check ?reduction ?(comparisons=[]) ?comparison_order (net:Petri.t) groups =
 let keys=Array.map(fun places->Array.to_list(Array.map(fun place->net.places.(place).id)places)
   |> List.sort String.compare |> String.concat "\000")groups in
 let supports=Array.map Array.of_list (transition_supports ?check ?reduction net groups) in
 let comparisons=if comparisons=[] then [] else
   let support=ordering_place_support ?reduction (Array.length net.places) groups in
   List.filter_map(fun (places,weight)->
     let fields=List.concat_map(Array.get support)places |>List.sort_uniq Int.compare in
     match fields with _::_::_ when List.length fields<=64->Some(fields,weight) | _->None
   )comparisons in
 Transition_order.order ?check ~comparisons ?comparison_order ~keys ~supports ()

let transition_order ?check ?reduction (net:Petri.t) groups =
 let permutation,report=transition_permutation ?check ?reduction net groups in
 Array.map(Array.get groups)permutation,report

let bounded_binary bounds =
  let groups=List.init (Array.length bounds) (fun i->[|i|]) in
  let width_z group=Z.of_int(max 1 (Z.numbits bounds.(group.(0)))) in
  let legacy_required=List.fold_left(fun n g->Z.add n (Z.mul (Z.of_int 2) (width_z g))) Z.zero groups in
  {compressed=false;bounds=Array.copy bounds;groups;width_z;legacy_required;ordering=None}

let required_variables = function
  | Legacy layout->layout.legacy_required
  | Reduced(_,layout,_)->layout.required

let prepare_legacy ?check ?floor_bounds (net:Petri.t) (config:Config.t) =
  let compressed=config.Config.encoding="nupn" in
  if compressed && not(Z.equal config.bound Z.one) then Status.fail Unsupported "NUPN encoding requires bound 1";
  let floor_bounds=match floor_bounds with
    | None->Array.make(Array.length net.Petri.places)config.bound
    | Some bounds when Array.length bounds=Array.length net.places->bounds
    | Some _->invalid_arg "Symbolic.prepare_legacy: floor bounds length mismatch" in
  let bounds=Array.mapi(fun i (place:Petri.place)->
    if compressed || config.bounds="uniform" then config.bound
    else Z.max floor_bounds.(i) place.initial)net.places in
  if not compressed && config.bounds="certified" && config.seed_repeated_bounds=Some true then
    Petri.seed_repeated_firing_bounds ~check:(Option.value ~default:ignore check)
      ~eligible:(fun _->true) net (Petri.initial net) bounds;
  let groups=if compressed then begin
      let groups=Nupn.groups ?check ~certificate:true net in
      if config.order="force" then Nupn.order_force ?check net groups else groups
    end else
    Array.to_list(Array.init (Array.length net.Petri.places) (fun i->[|i|])) in
  let width_z group=if compressed then Z.of_int(max 1 (Z.numbits(Z.of_int(Array.length group)))) else
    if config.encoding="binary" then Z.of_int(max 1 (Z.numbits bounds.(group.(0)))) else Z.succ bounds.(group.(0)) in
  let groups,ordering=if config.order="transition-interleaved" then
    let ordered,report=transition_order ?check net (Array.of_list groups) in
    Array.to_list ordered,Some report
   else groups,None in
  let required=List.fold_left(fun n g->Z.add n (Z.mul (Z.of_int 2) (width_z g))) Z.zero groups in
  {compressed;bounds;groups;width_z;legacy_required=required;ordering}

let prepare ?(check=(fun()->())) ?(progress=(fun _->())) ?(prefer_local_guards=false) ?floor_bounds ?certified_bounds ?certified_sums
    ?marking_certificates ?(comparison_supports=fun _->[])
    (net:Petri.t) (config:Config.t) =
  progress "legacy";
  if config.reduction<>"structural" || config.encoding="nupn" then
    Legacy(prepare_legacy ~check ?floor_bounds net config)
  else begin
    let timings=ref [] and last=ref(Unix.gettimeofday()) in
    let mark name=let now=Unix.gettimeofday() in timings:=(name,now-. !last)::!timings;last:=now in
    progress "reduction";
    let reduction=Layout.reduce ~check ~prefer_local_guards ?floor_bounds ?certified_bounds ?certified_sums
      ?marking_certificates net config in
    mark "reduction";progress "ordering";
    if Array.exists Fun.id (Array.mapi(fun i (p:Petri.place)->Z.gt p.initial (Reduction.bounds reduction).(i))net.places) then
      Status.fail Bound_exceeded "initial marking exceeds bound";
    let groups=Array.copy (Reduction.groups reduction) in
    let touches tr g=Array.exists(fun i->Petri.touches tr i)g.Reduction.places in
    let degree g=Array.fold_left(fun n tr->if touches tr g then n+1 else n)0 net.transitions in
    let ordering=ref None in
    if config.order="transition-interleaved" then begin
      let comparisons=comparison_supports reduction in
      let permutation,report=transition_permutation ~check ~reduction ~comparisons
        ~comparison_order:config.comparison_order net
        (Array.map(fun (group:Reduction.group)->group.places)groups) in
      let ordered=Array.map(Array.get groups)permutation in
      Array.blit ordered 0 groups 0 (Array.length groups);
      ordering:=Some report
    end else if config.order="nupn" then begin
      let rank=Array.make (Array.length net.places)0 in
      List.concat_map Array.to_list (Nupn.groups net) |> List.iteri(fun r i->rank.(i)<-r);
      Array.sort(fun a b->Int.compare rank.(a.Reduction.places.(0)) rank.(b.Reduction.places.(0)))groups
    end else if config.order="interaction" || config.order="hybrid" then
      Array.sort(fun a b->let c=Int.compare(degree b)(degree a) in if c=0 then compare a.Reduction.places b.Reduction.places else c)groups;
    if config.order="leaf-6" || config.order="hybrid" then begin
      let group_width g=Z.to_int(Z.min (Z.of_int 257)(Layout.group_width config reduction g)) in
      let remaining=ref(Array.to_list groups) and ordered=ref [] in
      while !remaining<>[] do
        check();let seed=List.hd !remaining in remaining:=List.tl !remaining;
        let factor=if config.representation="auto" && Config.local_relation config then 1 else 2 in
        let block=ref[seed] and used=ref(factor*group_width seed) and searching=ref true in
        while !searching do
          let candidates=List.filter(fun g-> !used+factor*group_width g<=6) !remaining in
          match candidates with []->searching:=false | first::rest->
            let score g=List.fold_left(fun n h->n+Array.fold_left(fun n tr->if touches tr g && touches tr h then n+1 else n)0 net.transitions)0 !block in
            let best=List.fold_left(fun a b->if score b>score a then b else a)first rest in
            remaining:=List.filter(fun g->g!=best) !remaining;used:= !used+factor*group_width best;block:= !block@[best]
        done;ordered:= !ordered @ !block
      done;Array.blit(Array.of_list !ordered)0 groups 0 (Array.length groups)
    end;
    mark "ordering";progress "layout";
    let reduction=Reduction.with_group_order reduction groups in
    let layout=Layout.make ~check net config reduction in mark "layout";
    let layout={layout with Layout.ordering= !ordering} in
    Reduced(reduction,layout,!timings)
  end

let check_capacity backend context required =
  if not(Config.fits backend required) then
    let engine=Config.backend_name backend in
    Status.fail Unsupported
      (Printf.sprintf "%s capacity exceeded%s: requires %s variables, maximum %d"
        engine context (Z.to_string required) (Config.variable_capacity backend))

(* A scoped timeout may interrupt compilation. Cache successful values only
   so another property can retry with its own budget. *)
module Deferred = struct
  type 'a state = Pending of (unit -> 'a) | Ready of 'a
  type 'a t = 'a state ref

  let create compute=ref(Pending compute)
  let of_value value=ref(Ready value)
  let is_val cell=match !cell with Ready _->true | Pending _->false
  let force cell=match !cell with
    | Ready value->value
    | Pending compute->
      let value=compute () in
      cell:=Ready value;
      value
end

module Make (B:Robdds.Intf.S with type var=int) = struct
  open B
  let defer=Deferred.create
  let all=function []->t | xs->conj xs
  let any=function []->f | xs->disj xs
  let eq a b=not' ((a &&& not' b) ||| (not' a &&& b))
  type field={current:int array; next:int array; slot:int option}
  type simple_update={condition:B.t;overwritten:int list;assigned:B.t}
  type transfer={source:VarsSet.t;target:VarsSet.t;
                 enter_source:int VarsMap.t;leave_source:int VarsMap.t;
                 enter_target:int VarsMap.t;leave_target:int VarsMap.t}
  type mixed_update={movement:transfer;project_source:VarsSet.t;project_target:VarsSet.t;fixed_values:B.t}
  type local_update=Simple of simple_update | Local_relation of transfer | Mixed of mixed_update
  let renamings pairs =
    let changed=List.filter(fun (before,after)->before<>after)pairs in
    VarsMap.from_list changed,VarsMap.from_list(List.map(fun (before,after)->after,before)changed)
  let transfer ?(source_map=[]) ~target_map pairs =
    let enter_source,leave_source=renamings source_map in
    let enter_target,leave_target=renamings target_map in
    {source=VarsSet.from_list(List.map fst pairs);target=VarsSet.from_list(List.map snd pairs);
     enter_source;leave_source;enter_target;leave_target}
  let paired_transfer pairs=transfer ~target_map:pairs pairs
  let pair_bits a b=List.combine (Array.to_list a) (Array.to_list b)
  let field_pairs field=pair_bits field.current field.next
  type loop_shortcut={transitions:string list;max_repetitions:int;variables:int}
  type metrics={mutable images:int;mutable preimages:int;mutable rounds:int;mutable queue_peak:int;mutable merges:int;mutable peak_nodes:int;mutable node_seconds:float;
                mutable overflow_predicates:int;mutable overflow_static_pruned:int;mutable skipped_images:int;
                mutable factored_families:int;mutable factored_transitions:int;mutable factored_factors:int;
                mutable planning_seconds:float;mutable planning_budget_seconds:float;mutable planning_budget_exhausted:bool;
                mutable same_write_unions:int;mutable same_write_merged:int;
                mutable transform_certificates:Transform_contract.t list;
                mutable loop_shortcuts:loop_shortcut list;mutable shortcut_images:int;
                mutable block_power_probes:int;mutable block_power_plans:int;
                mutable block_power_images:int;mutable block_power_hits:int;
                mutable block_power_max:int;
                mutable suffix_probes:int;mutable suffix_successes:int;
                mutable suffix_closures:int;mutable suffix_cache_hits:int}
  let metrics ()={images=0;preimages=0;rounds=0;queue_peak=0;merges=0;peak_nodes=0;node_seconds=0.;
                  overflow_predicates=0;overflow_static_pruned=0;skipped_images=0;factored_families=0;factored_transitions=0;factored_factors=0;
                  planning_seconds=0.;planning_budget_seconds=0.;planning_budget_exhausted=false;transform_certificates=[];
                  same_write_unions=0;same_write_merged=0;
                  loop_shortcuts=[];shortcut_images=0;block_power_probes=0;block_power_plans=0;
                  block_power_images=0;block_power_hits=0;block_power_max=0;
                  suffix_probes=0;suffix_successes=0;suffix_closures=0;suffix_cache_hits=0}
  type assignment_key =
    | Fixed of (int * Layout.assignment) list
    | Fixed_and_moving of (int * Layout.assignment) list * (int * Z.t) list
  type event={provenance:string list;update:local_update;assignment_key:assignment_key option;same_write_union:bool;read_support:int list;write_set:int list;relation:B.t Deferred.t; guard:B.t; overflow:B.t; affected:int list; level:int; id:string}
  type relation_partition={movement:transfer;factors:(B.t Deferred.t * VarsSet.t) array;written:VarsSet.t;relation:B.t Deferred.t;schedule:Symbolic_plan.schedule;expression:Symbolic_plan.relation;state_plan:Symbolic_plan.states;cache_key:string}
  type effect_fusion_stats={before:int;after:int;families:int;fused_transitions:int}
  type model={phase_components:(int * int) list option;phase_image:(event -> B.t -> B.t) option;and_exists_assign_except:(VarsSet.t -> B.t -> B.t -> B.t -> B.t -> B.t) option;and_exists_assign:(VarsSet.t -> B.t -> B.t -> B.t -> B.t) option;constraint_diagnostics:(string * Yojson.Safe.t) list;preparation_timings:(string * float) list;event_groups:event array array;filter_frontier:bool;relation_partitions:relation_partition list option;explore_events:event array;image_events:event array;preimage_events:event array;effect_fusion_stats:effect_fusion_stats;metrics:metrics;required_variables:int;net:Petri.t;config:Config.t;fields:field array;place_support:int list array;dependency:Dependency.t option;tokens:B.t array Deferred.t array option;reduction:Reduction.t option;bounds:Z.t array;certified:bool array;vars:int list;domain:B.t Deferred.t;initial:B.t;events:event array;global:B.t Deferred.t}

  let current_bits field = field.current
  let transfer_source transfer = transfer.source
  let fixed_values update = update.fixed_values

  let event_id (event:event) = event.id
  let event_update (event:event) = event.update
  let event_relation (event:event) = event.relation
  let event_guard (event:event) = event.guard
  let event_overflow (event:event) = event.overflow
  let event_write_set (event:event) = event.write_set
  let with_event_supports (event:event) ~read_support ~write_set = { event with read_support; write_set }

  let constraint_diagnostics model = model.constraint_diagnostics
  let preparation_timings model = model.preparation_timings
  let event_groups model = model.event_groups
  let phase_component_count model=Option.fold ~none:0 ~some:List.length model.phase_components
  let filters_frontier model = model.filter_frontier
  let relation_partition_count model = Option.fold ~none:0 ~some:List.length model.relation_partitions
  let relation_quantification_masks model = Option.fold ~none:[] ~some:(List.map(fun partition->VarsSet.elements partition.movement.source)) model.relation_partitions
  let relation_partitions model = Option.map(List.map(fun partition->partition.movement,Deferred.force partition.relation))model.relation_partitions
  let explore_events model = model.explore_events
  let image_events model = model.image_events
  let required_variables model = model.required_variables
  let net model = model.net
  let config model = model.config
  let fields model = model.fields
  let reduction model = model.reduction
  let bounds model = model.bounds
  let vars model = model.vars
  let initial model = model.initial
  let events model = model.events
  let global model = model.global

  let with_fresh_metrics model = { model with metrics = metrics () }
  let images model = model.metrics.images
  let rounds model = model.metrics.rounds
  let queue_peak model = model.metrics.queue_peak
  let merges model = model.metrics.merges
  let node_seconds model = model.metrics.node_seconds
  let overflow_predicates model = model.metrics.overflow_predicates
  let overflow_static_pruned model = model.metrics.overflow_static_pruned
  let skipped_images model = model.metrics.skipped_images
  let loop_shortcuts model = model.metrics.loop_shortcuts
  let shortcut_images model = model.metrics.shortcut_images
  let block_power_metrics model =
    let m=model.metrics in
    ["block_power_probes",`Int m.block_power_probes;"block_power_plans",`Int m.block_power_plans;
     "block_power_images",`Int m.block_power_images;"block_power_hits",`Int m.block_power_hits;
     "block_power_max",`Int m.block_power_max;
     "suffix_probes",`Int m.suffix_probes;"suffix_successes",`Int m.suffix_successes;
     "suffix_closures",`Int m.suffix_closures;"suffix_cache_hits",`Int m.suffix_cache_hits]

  let le bits constant =
    if Z.sign constant<0 then f
    else if Z.numbits constant>Array.length bits then t
    else
      let less=ref f and equal=ref t in
      for i=Array.length bits-1 downto 0 do
        let bit=asserttrue bits.(i) in
        if Z.testbit constant i then less:= !less ||| (!equal &&& not' bit);
        equal:= !equal &&& (if Z.testbit constant i then bit else not' bit)
      done; !less ||| !equal
  let value config bits n =
    if config.Config.encoding="one-hot" then
      if Z.sign n<0 || not(Z.fits_int n) || Z.to_int n>=Array.length bits then f
      else all(Array.to_list(Array.mapi(fun i v->assertvar v (i=Z.to_int n)) bits))
    else if Z.sign n<0 || Z.numbits n>Array.length bits then f
    else Array.to_list(Array.mapi(fun i v->assertvar v (Z.testbit n i)) bits) |> all
  let at_most config bits n =
    if config.Config.encoding="binary" then le bits n
    else Array.to_list(Array.mapi(fun i v->if Z.leq (Z.of_int i) n then asserttrue v else f) bits) |> any
  let compile_legacy ~backend plan (net:Petri.t) (config:Config.t) =
    let {compressed;bounds;groups;width_z;legacy_required=required;_}=plan in
    check_capacity backend "" required;
    let width group=Z.to_int(width_z group) in
    let groups=Array.of_list groups in
    let degree group=Array.fold_left(fun n (tr:Petri.transition)->
      if Array.exists(fun i->Petri.touches tr i)group then n+1 else n) 0 net.transitions in
    if config.order="nupn" && not compressed then begin
      let ids=Nupn.groups net |> List.concat_map Array.to_list |> Array.of_list in
      Array.iteri(fun i p->groups.(i)<-[|p|]) ids
    end else if config.order="interaction" || config.order="hybrid" then
      Array.sort(fun a b->let c=Int.compare(degree b)(degree a) in if c=0 then Int.compare a.(0) b.(0) else c) groups;
    if config.order="leaf-6" || config.order="hybrid" then begin
      (* Pack small, strongly interacting fields into six-variable leaf blocks. *)
      let coupling a b=Array.fold_left(fun n (tr:Petri.transition)->
        let touches group=Array.exists(fun i->Petri.touches tr i)group in
        if touches a && touches b then n+1 else n) 0 net.transitions in
      let remaining=ref(Array.to_list groups) and result=ref [] in
      while !remaining<>[] do
        let seed=List.hd !remaining in remaining:=List.tl !remaining;
        let block=ref[seed] and used=ref(2*width seed) in
        let continue=ref true in
        while !continue do
          let candidates=List.filter(fun g-> !used+2*width g<=6) !remaining in
          match candidates with
          | []->continue:=false
          | xs->
            let score g=List.fold_left(fun n h->n+coupling g h) 0 !block in
            let best=List.fold_left(fun best g->if score g>score best then g else best)(List.hd xs)(List.tl xs) in
            remaining:=List.filter(fun g->g!=best) !remaining;
            block:= !block @ [best];used:= !used+2*width best
        done;
        result:= !result @ !block
      done;
      Array.blit (Array.of_list !result) 0 groups 0 (Array.length groups)
    end;
    let fields=Array.make (Array.length net.places) {current=[||];next=[||];slot=None} in
    let widths=Array.map width groups in
    let bit_order=if List.mem config.order ["bit-interleaved";"transition-interleaved"] then
      Transition_order.bit_interleave widths (Array.init (Array.length groups) Fun.id)
      else Array.to_list(Array.mapi(fun group w->List.init w(fun bit->group,bit))widths)|>List.concat in
    let positions=Array.map(fun w->Array.make w 0)widths in
    List.iteri(fun position (group,bit)->positions.(group).(bit)<-position)bit_order;
    Array.iteri(fun group places->let w=widths.(group) in
      let current=Array.init w(fun b->2*positions.(group).(b))
      and next=Array.init w(fun b->2*positions.(group).(b)+1) in
      Array.iteri(fun slot i->fields.(i)<-{current;next;slot=if compressed then Some(slot+1) else None})places)groups;
    let vars=Array.to_list fields |> List.concat_map(fun x->Array.to_list x.current) |> List.sort_uniq Int.compare in
    let base_config=if compressed then {config with encoding="binary"} else config in
    let place_value fld bits n=match fld.slot with
      | None->value config bits n
      | Some slot->let occupied=value base_config bits (Z.of_int slot) in
        if Z.equal n Z.zero then not' occupied else if Z.equal n Z.one then occupied else f in
    let place_at_most fld _i n=match fld.slot with
      | None->at_most config fld.current n
      | Some _->if Z.sign n<0 then f else if Z.equal n Z.zero then place_value fld fld.current Z.zero else t in
    let field_domain i bits=if config.encoding="binary" then le bits bounds.(i) else
      (* Exactly one bit; pairwise exclusion avoids auxiliary variables. *)
      any (Array.to_list(Array.mapi(fun i _->all(Array.to_list(Array.mapi(fun j v->assertvar v (i=j)) bits))) bits)) in
    let domain=if compressed then all(Array.to_list(Array.map(fun group->le fields.(group.(0)).current (Z.of_int(Array.length group)))groups))
      else all(Array.to_list(Array.mapi(fun i x->field_domain i x.current) fields)) in
    let initial=domain &&& all(Array.to_list(Array.mapi(fun i fld->place_value fld fld.current net.places.(i).initial) fields)) in
    if Array.exists2(fun (p:Petri.place) bound->Z.gt p.initial bound)net.places bounds then
      Status.fail Bound_exceeded "initial marking exceeds bound";
    let group_of_place=Array.make (Array.length fields) 0 in
    Array.iteri(fun group->Array.iter(fun i->group_of_place.(i)<-group))groups;
    let events=Array.map(fun (tr:Petri.transition)->
      let guard=all(List.map(fun (i,pre)->not'(place_at_most fields.(i) i (Z.pred pre)))tr.pre) in
      let affected=ref [] and updates=ref [] and overflow=ref [] and level=ref 0 in
      let changed_groups=if compressed then List.map(fun (i,_)->group_of_place.(i))tr.delta
        |> List.sort_uniq Int.compare else [] in
      let places=if compressed then List.concat_map(fun g->Array.to_list groups.(g))changed_groups
        |> List.sort Int.compare else List.map fst tr.delta in
      List.iter(fun i->
        let fld=fields.(i) and delta=Petri.delta tr i in
        if Z.sign delta>0 then overflow:=not'(place_at_most fld i (Z.sub bounds.(i) delta))::!overflow;
          affected:=i::!affected;level:=max !level (Array.fold_left max 0 fld.current);
          let update=if compressed then
            let old=place_value fld fld.current Z.one and next=place_value fld fld.next Z.one in
            if Z.equal delta Z.zero then eq old next
            else if Z.equal delta Z.one then not' old &&& next
            else if Z.equal delta Z.minus_one then old &&& not' next
            else f
          else if config.encoding="one-hot" then
            any(List.init (Array.length fld.current)(fun n->let output=Z.add(Z.of_int n) delta in
              if Z.sign output<0 || Z.gt output bounds.(i) then f else asserttrue fld.current.(n) &&& value config fld.next output))
          else begin
            (* Addition modulo 2^width, guarded separately against overflow/underflow. *)
            let constant=Z.extract delta 0 (Array.length fld.current) and carry=ref f in
            all(Array.to_list(Array.mapi(fun b x->
              let a=asserttrue x and k=Z.testbit constant b in
              let sum=if k then eq a !carry else not'(eq a !carry) in
              let nextcarry=if k then a ||| !carry else a &&& !carry in
              carry:=nextcarry;eq (asserttrue fld.next.(b)) sum) fld.current))
          end in updates:=update::!updates
      )places;
      let overflow=guard &&& any !overflow in
      List.iter(fun gi->let group=groups.(gi) in
        updates:=le fields.(group.(0)).next (Z.of_int(Array.length group))::!updates)changed_groups;
      let update=Local_relation(paired_transfer(List.concat_map(fun i->field_pairs fields.(i)) !affected)) in
      let relation=guard &&& not' overflow &&& all !updates in
      {provenance=[tr.id];update;assignment_key=None;same_write_union=false;read_support=[];write_set=[];id=tr.id;guard;overflow;relation=Deferred.of_value relation;affected= !affected;level= !level}
    ) net.transitions in
    let full_relation (e:event)=Deferred.force e.relation &&& all(Array.to_list(Array.mapi(fun i fld->
      if List.mem i e.affected then t else all(List.map2 equal_var (Array.to_list fld.current) (Array.to_list fld.next)))fields)) in
    let global=defer(fun ()->any(Array.to_list(Array.map full_relation events))) in
    let place_support=Array.map(fun field->Array.to_list field.current)fields in
    {phase_components=None;phase_image=None;and_exists_assign_except=None;and_exists_assign=None;constraint_diagnostics=[];preparation_timings=[];event_groups=[||];filter_frontier=false;relation_partitions=None;explore_events=events;image_events=events;preimage_events=events;effect_fusion_stats={before=Array.length events;after=Array.length events;families=0;fused_transitions=0};metrics=metrics();required_variables=2*List.length vars;net;config;fields;place_support;dependency=None;tokens=None;reduction=None;bounds;certified=Array.make(Array.length bounds)false;vars;domain=Deferred.of_value domain;initial;events;global}
  (* Logical token bits keep the original places visible after elimination. *)
  let domain model=Deferred.force model.domain
  let token_bits_cached model i =
    match model.tokens with None -> false | Some tokens -> Deferred.is_val tokens.(i)

  let token_bits model i = match model.tokens with
    | Some tokens->Deferred.force tokens.(i)
    | None->let fld=model.fields.(i) in match fld.slot with
      | Some slot->[|value {model.config with encoding="binary"} fld.current (Z.of_int slot)|]
      | None when model.config.encoding="binary"->Array.map asserttrue fld.current
      | None->Array.init(max 1(Z.numbits model.config.bound))(fun bit->
        any(Array.to_list(Array.mapi(fun n v->if Z.testbit(Z.of_int n)bit then asserttrue v else f)fld.current)))
  let constant_bits width n=Array.init width(fun bit->if Z.testbit n bit then t else f)
  let compare_unsigned ~check left right =
    let at bits i=if i<Array.length bits then bits.(i) else f in
    let lower=ref t in
    for i=0 to max (Array.length left) (Array.length right)-1 do
      check();
      let a=at left i and b=at right i in
      lower:=(not' a &&& (b ||| !lower)) ||| (b &&& !lower)
    done;
    !lower

  let bits_le ?conjoin bits constant =
    let ( &&& )=Option.value ~default:(&&&) conjoin in
    let ( ||| )=Option.fold ~none:(|||) ~some:(fun conjoin a b->not'(conjoin (not' a) (not' b)))conjoin in
    if Z.sign constant<0 then f else if Z.numbits constant>Array.length bits then t else
    let less=ref f and same=ref t in
    for i=Array.length bits-1 downto 0 do
      if Z.testbit constant i then less:= !less ||| (!same &&& not' bits.(i));
      same:= !same &&& (if Z.testbit constant i then bits.(i) else not' bits.(i))
    done; !less ||| !same
  let add_bits ?conjoin width a b carry =
    let ( &&& )=Option.value ~default:(&&&) conjoin in
    let ( ||| )=Option.fold ~none:(|||) ~some:(fun conjoin a b->not'(conjoin (not' a) (not' b)))conjoin in
    let eq=Option.fold ~none:eq ~some:(fun _ a b->not' ((a &&& not' b) ||| (not' a &&& b)))conjoin in
    let carry=ref carry in
    Array.init width(fun i->let x=if i<Array.length a then a.(i) else f
      and y=if i<Array.length b then b.(i) else f in
      let result=eq (eq x y) !carry in
      carry:=(x &&& y) ||| (!carry &&& (x ||| y));result)
  let multiply_bits ?conjoin width bits coefficient =
    if Z.sign coefficient<0 then invalid_arg "multiply_bits: negative coefficient";
    let result=ref(Array.make width f) in
    for shift=0 to Z.numbits coefficient-1 do
      if Z.testbit coefficient shift then begin
        let shifted=Array.init width(fun bit->if bit>=shift && bit-shift<Array.length bits then bits.(bit-shift) else f) in
        result:=add_bits ?conjoin width !result shifted f
      end
    done;
    !result
  let divide_bits bits divisor =
    if Z.equal divisor Z.one then bits,t
    else if Z.popcount divisor=1 then begin
      let shift=min (Z.trailing_zeros divisor)(Array.length bits) in
      Array.sub bits shift (Array.length bits-shift),
      all(List.init shift(fun i->not' bits.(i)))
    end else begin
      (* The remainder is smaller than the divisor before each shift. *)
      let width=min (Array.length bits) (Z.numbits(Z.pred(Z.mul (Z.of_int 2) divisor))) in
      let remainder=ref(Array.make width f) in
      let quotient=Array.make(Array.length bits)f in
      let negative_divisor=constant_bits width (Z.neg divisor) in
      for i=Array.length bits-1 downto 0 do
        let shifted=Array.init width(fun j->if j=0 then bits.(i) else (!remainder).(j-1)) in
        let subtract=not'(bits_le shifted (Z.pred divisor)) in
        let difference=add_bits width shifted negative_divisor f in
        quotient.(i)<-subtract;
        remainder:=Array.map2(fun x y->(subtract &&& x) ||| (not' subtract &&& y))difference shifted
      done;
      quotient,bits_le !remainder Z.zero
    end
  let affine_numerator ?conjoin bounds tokens (constant,terms,_) =
    let lower,upper=List.fold_left(fun (low,high)(i,c)->
      let limit=Z.mul c bounds.(i) in
      if Z.sign c<0 then Z.add low limit,high else low,Z.add high limit
    )(constant,constant)terms in
    let signed=Z.sign lower<0 in
    let width=if signed then 1+max (Z.numbits(Z.pred(Z.abs lower)))(Z.numbits(Z.max Z.zero upper))
      else max 1(Z.numbits upper) in
    let bits=List.fold_left(fun bits (i,c)->
      let product=multiply_bits ?conjoin width (Deferred.force tokens.(i))(Z.abs c) in
      if Z.sign c<0 then add_bits ?conjoin width bits (Array.map not' product)t
      else add_bits ?conjoin width bits product f
    )(constant_bits width constant)terms in
    bits,(if signed then not' bits.(width-1) else t)

  let signed_le ?conjoin bits nonnegative limit =
    let ( &&& )=Option.value ~default:(&&&) conjoin in
    let ( ||| )=Option.fold ~none:(|||) ~some:(fun conjoin a b->not'(conjoin (not' a) (not' b)))conjoin in
    if Z.sign limit>=0 then not' nonnegative ||| bits_le ?conjoin bits limit
    else not' nonnegative &&& bits_le ?conjoin bits (Z.add limit (Z.shift_left Z.one (Array.length bits)))

  (* Compile a weighted inequality by branching on its predicates in variable
     order. Its remaining weight bounds prune thresholds and the suffix gcd
     merges thresholds that describe the same comparison. *)
  let weighted_le ?report ?conjoin ~check terms limit =
    let ( &&& )=Option.value ~default:(&&&) conjoin in
    let ( ||| )=Option.fold ~none:(|||) ~some:(fun conjoin a b->
      not'(conjoin (not' a) (not' b)))conjoin in
    let n=Array.length terms in
    let maximum=Array.make (n+1) Z.zero and divisor=Array.make (n+1) Z.zero in
    for i=n-1 downto 0 do
      let _,weight=terms.(i) in
      maximum.(i)<-Z.add weight maximum.(i+1);
      divisor.(i)<-Z.gcd weight divisor.(i+1)
    done;
    let memo=Array.init n(fun _->Hashtbl.create 8) in
    let remaining=ref 100_000 in
    let exception Too_many_thresholds in
    let rec visit i limit =
      if Z.sign limit<0 then f
      else if Z.geq limit maximum.(i) then t
      else begin
        let limit=if Z.equal divisor.(i) Z.one then limit else Z.sub limit (Z.erem limit divisor.(i)) in
        match Hashtbl.find_opt memo.(i) limit with
        | Some result->result
        | None->
          check();
          if !remaining=0 then raise Too_many_thresholds;
          decr remaining;
          if !remaining land 1023=0 then Option.iter(fun f->f (100_000- !remaining))report;
          let predicate,weight=terms.(i) in
          let without=visit (i+1) limit in
          let with_bit=visit (i+1) (Z.sub limit weight) in
          (* All weights are positive, so with_bit implies without. *)
          let result=without &&& (not' predicate ||| with_bit) in
          Hashtbl.add memo.(i) limit result;
          result
      end in
    try Some(visit 0 limit) with Too_many_thresholds->None

  let token_sum_domain ~check ~conjoin model total =
    let places=Array.length model.net.places in
    let encoded_sum=match model.reduction with
      | None->false
      | Some reduction->
        let open Petri_reduction.Equations in
        let covers size coefficient terms =
          List.length terms=size &&
          List.for_all(fun (_,weight)->Z.equal weight coefficient)terms in
        (* The layout can already enforce the sum by reconstructing one
           place, or by keeping the equation as a residual constraint. *)
        List.exists(fun (_,eq)->
          check();
          let constant,terms,unit=numerator eq in
          Z.equal constant (Z.mul total unit) && covers (places-1) (Z.neg unit) terms
        )(Reduction.equations reduction) ||
        List.exists(fun eq->
          check();
          let constant,terms,unit=numerator eq in
          (Z.equal constant (Z.mul total unit) && covers places (Z.neg unit) terms) ||
          (Z.equal constant (Z.neg(Z.mul total unit)) && covers places unit terms)
        )(Reduction.residual reduction) in
    let valid=domain model in
    if encoded_sum then Some valid else
    let terms=Array.to_list(Array.mapi(fun place support->
      check();
      let rank=List.fold_left max 0 support in
      token_bits model place |> Array.to_list |> List.mapi(fun bit predicate->
        rank,(predicate,Z.shift_left Z.one bit))
    )model.place_support) |> List.concat
      |> List.stable_sort(fun (a,_) (b,_)->V.compare a b)
      |> List.map snd |> Array.of_list in
    Option.bind (weighted_le ~check ~conjoin terms total) (fun at_most->
      Option.map(fun below->conjoin valid (conjoin at_most (not' below)))
        (weighted_le ~check ~conjoin terms (Z.pred total)))

  let compile_reduced ?(check=(fun()->())) ?(progress=(fun _->())) ?profile_events
      ~automatic ~constraints ~probe_and ~backend ~defer_relations reduction (layout:Layout.t) timings (net:Petri.t) (config:Config.t) =
    let groups=Reduction.groups reduction in
    let bounds=Reduction.bounds reduction in
    let counters=Reduction.counters reduction in
    let invariant_bounds=Reduction.invariant_bounds reduction in
    let overflow_certificates=Hashtbl.create 128 in
    let removed_overflow_terms=ref 0 in
    let impossible_overflow=
      let sums=Reduction.marking_sums reduction in
      if not automatic || sums=[] then fun _ _ _->false else
      let limits=Array.mapi(fun p known->if known then Some bounds.(p) else None)invariant_bounds in
      let impossible=Marking_facts.guard_checker ~check ~limits sums in
      fun guard place limit->
        let demand=Marking_facts.merge_guards guard [place,Z.max Z.zero (Z.succ limit)] in
        let excluded=match Hashtbl.find_opt overflow_certificates demand with
          | Some excluded->excluded
          | None->
            let excluded=impossible demand in
            Hashtbl.add overflow_certificates demand excluded;
            excluded in
        if excluded then incr removed_overflow_terms;
        excluded in
    let disabled_transitions=Reduction.disabled_transitions reduction in
    let representatives=Reduction.transition_representative reduction in
    if automatic then
      Progress.write "structural-pruning.json" (`Assoc[
        "state_variables",`String(Z.to_string layout.state);
        "positive_marking_sums",`Int(List.length (Reduction.marking_sums reduction));
        "retained_guard_places",`List(List.rev_map(fun p->`String net.places.(p).id)
          (Reduction.retained_guards reduction));
        "transitions",`Int(Array.length net.transitions);
        "disabled_transitions",`Int(Array.fold_left(fun n disabled->if disabled then n+1 else n)0 disabled_transitions);
        "exploration_transitions",`Int(Array.fold_left ( + ) 0
          (Array.mapi(fun i representative->if i=representative && not disabled_transitions.(i)
            then 1 else 0)representatives))]);
    let preparation_timings=ref timings and last=ref(Unix.gettimeofday()) in
    let mark name=let now=Unix.gettimeofday() in preparation_timings:=(name,now-. !last)::!preparation_timings;last:=now in
    let active_event=ref None and completed_events=ref 0 in
    let event_timings=Hashtbl.create 8 in
    let next_event_report=ref 0. in
    let report_event index id stage =
      let now=Unix.gettimeofday() in
      if now>= !next_event_report then begin
        next_event_report:=now+.2.;
        progress (Printf.sprintf "events %d/%d %s %s" (index+1)
          (Array.length net.transitions) id stage)
      end in
    let event_sample step details =
      match profile_events,!active_event with
      | Some emit,Some(index,id)->
        let timings=Hashtbl.fold(fun name (calls,seconds) acc->
          (name,`Assoc["calls",`Int calls;"seconds",`Float seconds])::acc)event_timings [] in
        emit step (["event_index",`Int index;"transition",`String id;
                    "completed_events",`Int !completed_events;"timings",`Assoc timings] @ details)
      | _->() in
    let time_event step f=match profile_events with
      | None->
        Option.iter(fun (index,id)->report_event index id step) !active_event;
        f ()
      | Some _->
        let started=Unix.gettimeofday() in
        event_sample step [];
        let value=f () in
        let calls,seconds=Option.value ~default:(0,0.)(Hashtbl.find_opt event_timings step) in
        Hashtbl.replace event_timings step (calls+1,seconds+.(Unix.gettimeofday()-.started));
        value in
    check_capacity backend " after reductions and local update planning" layout.required;
    progress "fields";
    let interleaved=Some(state_positions config layout) in
    let stable=Layout.frame ?interleaved layout ~changed:[] in
    let n=Array.length net.places in
    let group_of_place=Layout.groups_by_place n groups in
    let fields=Array.make n {current=[||];next=[||];slot=None} in
    let now=Array.make n (Deferred.of_value [||]) and stored=Array.make n [||]
    and domains=ref [] and code_domains=ref [] in
    let is_counter=Array.make n false in
    let binary={config with encoding="binary"} in
    let max_code g=Z.of_int(Array.length g.Reduction.places-(if g.exact then 1 else 0)) in
    let counter_bound i=Reduction.counter_bound counters.(i) bounds.(i) in
    let group_bits g variables=match g.Reduction.kind with
      | Reduction.Counter->
        let bound=counter_bound g.places.(0) in
        let bits=if Z.equal bound Z.zero then [|f|]
          else if config.encoding="binary" then Array.map asserttrue variables
          else Array.init(Z.numbits bound)(fun bit->
            any(Array.to_list(Array.mapi(fun n v->if Z.testbit(Z.of_int n)bit then asserttrue v else f)variables))) in
        [|bits|]
      | Reduction.Exclusive->
        Array.mapi(fun slot _->[|value binary variables (Z.of_int(slot+(if g.exact then 0 else 1)))|])g.places in
    let group_domain g variables bits=match g.Reduction.kind with
      | Reduction.Exclusive->le variables (max_code g)
      | Reduction.Counter->
        let bound=counter_bound g.places.(0) in
        if config.encoding="one-hot" && Array.length variables>0 then
          any(List.init(Array.length variables)(fun j->value config variables (Z.of_int j)))
        else bits_le bits.(0) bound in
    Array.iteri(fun i constant->Option.iter(fun v->
      now.(i)<-defer(fun ()->constant_bits(max 1(Z.numbits v))v))constant)(Reduction.constants reduction);
    let local=Config.local_relation config in
    Array.iteri(fun gi g->
      check();
      let current=stable.source.(gi) in
      let field={current;next=stable.target.(gi);slot=None} in
      let bits=group_bits g current in
      Array.iteri(fun j i->
        fields.(i)<-field;
        stored.(i)<-bits.(j);
        is_counter.(i)<-g.Reduction.kind=Reduction.Counter;
        let counter=counters.(i) in
        now.(i)<-defer(fun ()->if is_counter.(i) && not(Z.equal counter.step Z.one) then
          let width=max 1(Z.numbits bounds.(i)) in
          add_bits width (multiply_bits width bits.(j) counter.step) (constant_bits width counter.residue) f
        else bits.(j))
      )g.Reduction.places;
      let factor=defer(fun ()->group_domain g current bits) in
      domains:=factor::!domains;
      if g.kind=Reduction.Exclusive then code_domains:=factor::!code_domains
    )groups;
    (* Affine terms only refer to stored places. Expand binary and one-hot
       counters in their physical variables and exclusive places in their
       code predicates. Negative weights use complemented predicates. *)
    let comparison ?place equation =
      let (constant,terms,denominator as numerator)=Petri_reduction.Equations.numerator equation in
      let numeric=defer(fun ()->affine_numerator bounds now numerator) in
      let weights=defer(fun ()->
        let offset=ref constant and weighted=ref [] in
        let add rank predicate weight =
          if Z.sign weight<0 then begin
            offset:=Z.add !offset weight;
            weighted:=(rank,not' predicate,Z.neg weight)::!weighted
          end else if Z.sign weight>0 then weighted:=(rank,predicate,weight)::!weighted in
        List.iter(fun(i,coefficient)->
          let variables=fields.(i).current in
          if is_counter.(i) then begin
            let counter=counters.(i) in
            offset:=Z.add !offset (Z.mul coefficient counter.residue);
            let scale=Z.mul coefficient counter.step in
            Array.iteri(fun bit variable->
              let weight=if config.encoding="one-hot" then Z.mul scale (Z.of_int bit)
                else Z.shift_left scale bit in
              add variable (asserttrue variable) weight
            )variables
          end else
            let rank=Array.fold_left max 0 variables in
            add rank stored.(i).(0) coefficient
        )terms;
        let ordered=Array.of_list !weighted in
        Array.stable_sort(fun (a,_,_) (b,_,_)->V.compare a b)ordered;
        !offset,Array.map(fun (_,predicate,weight)->predicate,weight)ordered
      ) in
      let comparisons=Hashtbl.create 8 in
      let le limit=match Hashtbl.find_opt comparisons limit with
        | Some result->result
        | None->
          let details=defer(fun ()->["terms",`Int(List.length terms);"limit",`String(Z.to_string limit);
                            "place",(match place with None->`Null | Some id->`String id)]) in
          let affine_sample step more=match profile_events with
            | Some _->event_sample step (more @ Deferred.force details)
            | None->Option.iter(fun (index,id)->
                let place=Option.value ~default:"equation" place in
                report_event index id (step^" "^place)) !active_event in
          affine_sample "affine_weights" [];
          let offset,weights=Deferred.force weights in
          let bits=["weighted_bits",`Int(Array.length weights)] in
          affine_sample "affine_direct" bits;
          let last_sample=ref 0. in
          let report thresholds=
            let now=Unix.gettimeofday() in
            if now-. !last_sample>=5. then begin
              last_sample:=now;
              affine_sample "affine_direct" (("thresholds",`Int thresholds)::bits)
            end in
          let result=match weighted_le ~report ~check weights (Z.sub limit offset) with
            | Some direct->direct
            | None->
              affine_sample "affine_numeric_fallback" bits;
              let bits,nonnegative=Deferred.force numeric in
              affine_sample "affine_numeric_compare" ["numeric_bits",`Int(Array.length bits)];
              signed_le bits nonnegative limit in
          Hashtbl.add comparisons limit result;
          result in
      le,numeric,denominator in
    let reconstructed=Array.make n None in
    let implied_bounds=Reduction.implied_bounds reduction in
    let token_support=Array.map(fun field->Array.to_list field.current)fields in
    List.iter(fun(i,equation)->
      check();
      let le,numeric,denominator=comparison ~place:net.places.(i).id equation in
      let divided=defer(fun ()->let bits,_=Deferred.force numeric in divide_bits bits denominator) in
      now.(i)<-defer(fun ()->fst (Deferred.force divided));
      let place_le limit=le (Z.mul limit denominator) in
      reconstructed.(i)<-Some place_le;
      domains:=defer(fun ()->
        let in_range=not' (le Z.minus_one) &&& place_le bounds.(i) in
        if Z.equal denominator Z.one then in_range
        else in_range &&& snd (Deferred.force divided)
      )::!domains;
      token_support.(i)<-List.concat_map(fun (j,_)->token_support.(j))equation.Petri_reduction.Equations.terms
    )(Reduction.equations reduction);
    List.iter(fun equation->
      check();
      let le,_,_=comparison equation in
      domains:=defer(fun ()->not' (le Z.minus_one) &&& le Z.zero)::!domains
    )(Reduction.residual reduction);
    Array.iteri(fun i bits->if not is_counter.(i) && Option.is_none reconstructed.(i) then
      domains:=defer(fun ()->bits_le (Deferred.force bits) bounds.(i))::!domains)now;
    let place_le i limit=
      if Z.sign limit<0 then f
      else if Z.geq limit bounds.(i) then t
      else match reconstructed.(i) with
        | Some compare->compare limit
        | None when is_counter.(i)->bits_le stored.(i)(Reduction.counter_at_most counters.(i) limit)
        | None->bits_le (Deferred.force now.(i))limit in
    let unique xs=List.sort_uniq Int.compare xs in
    (* A learned predicate must hold at every reachable marking. Only embed
       it into a local relation if this introduces no new read variables. *)
    let initial_marking=defer(fun ()->Petri.initial net) in
    let rejections=Hashtbl.create 8 in
    let reject reason =
      let count=Option.value ~default:0 (Hashtbl.find_opt rejections reason) in
      Hashtbl.replace rejections reason (count+1) in
    let exception Constraint_budget of string in
    let node_limit=4096 in
    let preparation_deadline=Unix.gettimeofday()+.min 2. (config.timeout*.0.05) in
    let admitted=List.filter_map(fun constraint_->
      check();
      let until=min preparation_deadline (Unix.gettimeofday()+.0.15) in
      let operations=ref 0 in
      let budget () =
        check();
        if Unix.gettimeofday()>=until || !operations>=8192 then
          raise (Constraint_budget "encoding_work") in
      let conjoin a b =
        budget();incr operations;
        match probe_and a b with
        | None->raise (Constraint_budget "encoding_work")
        | Some result->
          if count_nodes result>node_limit then raise (Constraint_budget "encoding_nodes");
          result in
      let rec holds = function
        | At_most(limit,terms)->
          let marking=Deferred.force initial_marking in
          Z.leq (List.fold_left(fun n (p,w)->Z.add n (Z.mul marking.(p) w))Z.zero terms) limit
        | All fs->List.for_all holds fs
        | Any fs->List.exists holds fs
        | Not f->not(holds f) in
      let rec support acc = function
        | At_most(_,terms)->List.fold_left(fun acc (p,_)->
            budget();List.rev_append token_support.(p) acc)acc terms
        | All fs | Any fs->List.fold_left support acc fs
        | Not f->support acc f in
      let disjoin a b=not'(conjoin (not' a) (not' b)) in
      let rec compile constraint_ =
        budget();
        match constraint_ with
        | At_most(limit,[i,w]) when Z.equal w Z.one->
          if Z.geq limit bounds.(i) then t else bits_le ~conjoin (Deferred.force now.(i)) limit
        | At_most(limit,[i,w]) when Z.equal w Z.minus_one->
          let upper=Z.pred(Z.neg limit) in
          if Z.geq upper bounds.(i) then f else not'(bits_le ~conjoin (Deferred.force now.(i)) upper)
        | At_most(limit,terms)->
          let magnitude=List.fold_left(fun n (p,w)->Z.add n (Z.mul bounds.(p) (Z.abs w)))
            (Z.abs limit)terms in
          if Z.numbits magnitude>8192/max 1 (List.length terms) then
            raise (Constraint_budget "arithmetic_work");
          let bits,nonnegative=affine_numerator ~conjoin bounds now (Z.neg limit,terms,Z.one) in
          signed_le ~conjoin bits nonnegative Z.zero
        | All fs->List.fold_left(fun acc f->conjoin acc (compile f))t fs
        | Any fs->List.fold_left(fun acc f->disjoin acc (compile f))f fs
        | Not f->not'(compile f) in
      try
        let support=unique(support [] constraint_) in
        if not(holds constraint_) then Status.fail Internal_error "certified predicate excludes the initial marking";
        let predicate=compile constraint_ in
        let nodes=count_nodes predicate in
        if nodes>node_limit then raise (Constraint_budget "encoding_nodes");
        if equals predicate t then (reject "tautology";None) else Some(support,predicate,nodes)
      with Constraint_budget reason->reject reason;None
    )constraints
    |>List.sort (fun (_,_,a) (_,_,b)->Int.compare a b) in
    let by_variable=Hashtbl.create 32 in
    List.iter(fun (support,predicate,_)->match support with
      | []->()
      | first::_->
        let previous=Option.value ~default:[] (Hashtbl.find_opt by_variable first) in
        Hashtbl.replace by_variable first ((support,predicate)::previous))admitted;
    let constrained_events=ref 0 and pruned_events=ref 0 in
    let guard_nodes_before=ref 0 and guard_nodes_after=ref 0 in
    let guard_budget=ref 2048 in
    mark "fields";progress "domain";
    let phase=
      if automatic && config.encoding="binary" &&
        List.mem config.exam ["LTLCardinality";"LTLFireability"] &&
        Array.for_all2 (||) (Reduction.certified reduction) invariant_bounds
      then Phase_domain.detect ~check net reduction else None in
    let relaxed_domain=automatic && config.encoding="binary" &&
      List.mem config.exam ["LTLCardinality";"LTLFireability"] &&
      Array.for_all2 (||) (Reduction.certified reduction) invariant_bounds &&
      (Option.is_some phase ||
       List.exists(fun (_,eq)->Reduction.dense_domain_equation eq)(Reduction.equations reduction)) in
    (* The relaxed universe is used only for a product starting at the true
       initial marking. Certified bounds ensure that every transition out of
       a reachable state, including its enabledness, is still represented
       exactly. Extra bit patterns cannot become reachable. *)
    let phase_factor (phase:Phase_domain.t) =
      let group=groups.(phase.group) in
      let bits=stable.source.(phase.group) in
      let masks=Array.map(List.filter(fun p->is_counter.(p) && Array.length fields.(p).current>0))phase.zeros in
      let restrictions=Array.fold_left(fun n xs->n+List.length xs)0 masks in
      if restrictions=0 || restrictions>1024 then t else
      let parts=Array.mapi(fun i places->
        if i=0 && group.exact then f else
        let code=Z.of_int(i-(if group.exact then 1 else 0)) in
        value {config with encoding="binary"} bits code &&&
          all(List.map(fun p->place_le p Z.zero)places))masks in
      let rec join i root =
        if i=Array.length parts then root else begin
          check();
          let joined=root ||| parts.(i) in
          if count_nodes joined>50_000 then t else join (i+1) joined
        end in
      join 0 f in
    let domain=defer(fun ()->
      let base=if relaxed_domain then all(List.map Deferred.force !code_domains) &&&
          Option.fold ~none:t ~some:phase_factor phase
        else all(List.map Deferred.force !domains) in
      if admitted=[] then base else begin
        let before=count_nodes base in
        let limit=before+node_limit in
        let until=Unix.gettimeofday()+.min 2. (config.timeout*.0.05) in
        let accepted=ref 0 and skipped=ref 0 in
        let result=List.fold_left(fun domain (_,factor,_)->
          check();
          match if Unix.gettimeofday()<until then probe_and domain factor else None with
          | Some joined when count_nodes joined<=limit->incr accepted;joined
          | _->incr skipped;domain)base admitted in
        Progress.write "certified-domain-application.json" (`Assoc[
          "before_nodes",`Int before;"after_nodes",`Int(count_nodes result);
          "applied",`Int !accepted;"budget_skipped",`Int !skipped]);
        result
      end) in
    mark "domain";progress "initial";
    let initial=all(Array.to_list(Array.map(fun g->
      let first=g.Reduction.places.(0) in
      match g.kind with
      | Reduction.Counter->
        if Array.length fields.(first).current=0 then t
        else value config fields.(first).current
          (Reduction.counter_value counters.(first) net.places.(first).initial)
      | Reduction.Exclusive->
        let slot=Array.find_index(fun i->Z.sign net.places.(i).initial>0)g.places in
        let code=match slot with None->0 | Some i->i+(if g.exact then 0 else 1) in
        value {config with encoding="binary"} fields.(first).current (Z.of_int code)
    )groups)) in
    mark "initial";progress "events";
    let vars=Array.to_list fields |> List.concat_map(fun fld->Array.to_list fld.current) |> List.sort_uniq Int.compare in
    let phase_disabled=ref 0 in
    let events=Array.mapi(fun ti (tr:Petri.transition)->check();
      active_event:=Some(ti,tr.id);
      report_event ti tr.id "begin";
      let empty_pre=Option.fold ~none:false ~some:(fun (p:Phase_domain.t)->
        match p.sources.(ti) with
        | None->false
        | Some src->List.exists(fun (place,_)->List.mem place p.zeros.(src))tr.pre)phase in
      if empty_pre then incr phase_disabled;
      if disabled_transitions.(ti) || empty_pre then
        {provenance=[tr.id];update=Local_relation(paired_transfer []);assignment_key=None;same_write_union=false;read_support=[];write_set=[];relation=Deferred.of_value f;guard=f;overflow=f;affected=[];level=0;id=tr.id}
      else begin
      let predicates=time_event "guard_predicates" (fun()->
        List.map(fun (i,pre)->not'(place_le i (Z.pred pre)))tr.pre) in
      let read_support=List.concat_map(fun i->
        if Option.is_some reconstructed.(i) && (invariant_bounds.(i) || implied_bounds.(i)) &&
           Z.sign(Petri.pre tr i)=0 then []
        else token_support.(i))(Petri.Arcs.touched tr) |> unique in
      let guard=time_event "guard_conjunction" (fun()->
        let guard=all predicates in
        if !guard_budget=0 || admitted=[] || equals guard f then guard else
        let restrict guard (support,predicate) =
          if !guard_budget=0 || equals guard f ||
             not(List.for_all(fun v->List.mem v read_support)support) then guard
          else begin
            decr guard_budget;
            let before=count_nodes guard in
            match probe_and guard predicate with
            | None->reject "guard_work";guard
            | Some restricted->
              let after=count_nodes restricted in
              if after>before then (reject "guard_growth";guard)
              else if equals guard restricted then guard
              else begin
                guard_nodes_before:= !guard_nodes_before+before;
                guard_nodes_after:= !guard_nodes_after+after;
                restricted
              end
          end in
        let constrained=List.fold_left(fun guard variable->
          match Hashtbl.find_opt by_variable variable with
          | None->guard | Some candidates->List.fold_left restrict guard candidates)guard read_support in
        if not(equals constrained guard) then begin
          incr constrained_events;
          if equals constrained f then incr pruned_events
        end;
        constrained) in
      let changed=layout.affected.(ti) in
      let assignments=layout.assignments.(ti) in
      let relational=if layout.compact then Layout.relational_groups assignments else changed in
      let affected=List.concat_map(fun gi->Array.to_list groups.(gi).places)changed in
      let overflow=time_event "overflow" (fun()->guard &&& any(List.filter_map(fun (i,delta)->
        if Z.sign delta<=0 || invariant_bounds.(i) || implied_bounds.(i) then None else
        let limit=Z.sub bounds.(i)delta in
        if impossible_overflow tr.pre i limit then None
        else Some(not'(place_le i limit)))tr.delta)) in
      let update,assignment_key,write_set,relation=time_event "update_relation" (fun()->
        let key=List.filter_map(fun (gi,assignment)->Option.map(fun value->gi,value)assignment)assignments in
        let assigned_values ()=
          let bindings=List.concat_map(fun (gi,assignment)->match assignment with
            | Layout.Values values->List.map(fun (i,n)->fields.(i).current,value config fields.(i).current n)values
            | Layout.Code code->let current=stable.source.(gi) in [current,value binary current code]
          )key in
          List.concat_map(fun (vars,_)->Array.to_list vars)bindings |> unique,all(List.map snd bindings) in
        if layout.compact && relational=[] then begin
          let write_set,assigned=assigned_values() in
          Simple{condition=guard &&& not' overflow;overwritten=write_set;assigned},
          Some(Fixed key),write_set,Deferred.of_value f
        end else begin
          let frame=if layout.shared_temporaries then Layout.frame ?interleaved layout ~changed:relational else stable in
          let pairs=List.concat_map(fun gi->pair_bits frame.source.(gi) frame.target.(gi))relational in
          let movement=if layout.shared_temporaries then begin
            let from_stable bits=Array.to_list(Array.map2 pair_bits stable.source bits) |> List.concat in
            transfer ~source_map:(from_stable frame.source) ~target_map:(from_stable frame.target) pairs
          end else paired_transfer pairs in
          let write_set=List.concat_map(fun gi->Array.to_list stable.source.(gi))changed in
          (* The guard and overflow checks preserve the reconstructed places.
             Each stored field has its own domain and update on the scratch bits. *)
          let relation=defer(fun ()->
            let constraints=List.map(fun gi->
              check();
              let g=groups.(gi) in
              let variables=frame.target.(gi) in
              let bits=group_bits g variables in
              let source=if layout.shared_temporaries then group_bits g frame.source.(gi)
                else Array.map(fun i->stored.(i))g.places in
              let updates=Array.to_list(Array.mapi(fun j i->
                let next=bits.(j) in
                let delta=Petri.delta tr i in
                let delta=if is_counter.(i) then Reduction.counter_delta counters.(i) delta else delta in
                let expected=add_bits (Array.length next) source.(j)(constant_bits (Array.length next) delta)f in
                let matches=all(Array.to_list(Array.map2 eq expected next)) in
                if is_counter.(i) then matches else matches &&& bits_le next bounds.(i)
              )g.places) in
              all(group_domain g variables bits::updates)
            )relational in
            let relation=all constraints in
            if local then relation else guard &&& not' overflow &&& relation) in
          if not defer_relations && representatives.(ti)=ti then ignore(Deferred.force relation);
          let update,assignment_key=match key with
            | []->Local_relation movement,None
            | _->
              let overwritten,assigned=assigned_values() in
              let project_source=List.fold_left(fun mask v->
                  VarsSet.add (Option.value ~default:v (VarsMap.find_opt v movement.enter_source)) mask)
                  movement.source overwritten in
              (* The deferred local relation depends only on the moving
                 fields and their effects. The fixed fields need not have
                 the same old codes to share the same assignment. *)
              let assignment_key=if not local then None else
                let deltas=List.filter(fun (p,_)->List.mem group_of_place.(p) relational)tr.delta in
                Some(Fixed_and_moving(key,deltas)) in
              Mixed{movement;project_source;project_target=VarsSet.from_list overwritten;fixed_values=assigned},
              assignment_key in
          update,assignment_key,write_set,relation
        end) in
      let level=List.fold_left max 0 write_set in
      Option.iter(fun _->incr completed_events;event_sample "event_complete" [];active_event:=None)profile_events;
      {provenance=[tr.id];update;assignment_key;same_write_union=false;read_support;write_set;id=tr.id;guard;overflow;affected;level;relation}
      end
    )net.transitions in
    mark "events";
    let global=defer(fun ()->any(Array.to_list(Array.map(fun (e:event)->Deferred.force e.relation &&& all(Array.to_list(Array.mapi(fun i fld->
      if List.mem i e.affected then t else all(List.map2 equal_var(Array.to_list fld.current)(Array.to_list fld.next)))fields)))events))) in
    let place_support=Array.map(List.sort_uniq Int.compare)token_support in
    let constraint_diagnostics=
      (if Hashtbl.length overflow_certificates=0 then [] else [
        "overflow_guard_signatures",`Int(Hashtbl.length overflow_certificates);
        "certified_overflow_terms_removed",`Int !removed_overflow_terms]) @
      (if relaxed_domain then ["ltl_domain",`String "reachable_state_overapproximation";
        "control_phases",`Int(Option.fold ~none:0 ~some:(fun p->Array.length p.Phase_domain.zeros)phase);
        "phase_disabled_transitions",`Int !phase_disabled] else []) @
      (if constraints=[] then [] else [
        "candidates",`Int(List.length constraints);"encoded",`Int(List.length admitted);
        "domain_factors",`Int(List.length admitted);
        "guard_nodes_before",`Int !guard_nodes_before;"guard_nodes_after",`Int !guard_nodes_after;
        "rejected",`Assoc(Hashtbl.to_seq rejections |> Seq.map(fun (reason,n)->reason,`Int n) |> List.of_seq);
        "constrained_events",`Int !constrained_events;"disabled_events",`Int !pruned_events]) in
    {phase_components=None;phase_image=None;and_exists_assign_except=None;and_exists_assign=None;constraint_diagnostics;preparation_timings=List.rev !preparation_timings;event_groups=[||];filter_frontier=false;relation_partitions=None;explore_events=events;image_events=events;preimage_events=events;effect_fusion_stats={before=Array.length events;after=Array.length events;families=0;fused_transitions=0};metrics=metrics();required_variables=Z.to_int layout.required;net;config;fields;place_support;dependency=None;tokens=Some now;reduction=Some reduction;bounds;certified=Reduction.certified reduction;vars;domain;initial;events;global}
  let full_relation model (e:event)=Deferred.force e.relation &&& all(Array.to_list(Array.mapi(fun i fld->
    if List.mem i e.affected then t else all(List.map2 equal_var (Array.to_list fld.current) (Array.to_list fld.next)))model.fields))
  let full_image model relation states =
    let pairs=Array.to_list model.fields |> List.concat_map field_pairs in
    let _,leave_target=renamings pairs in
    and_exists_flip (VarsSet.from_list model.vars) leave_target states relation
  let full_preimage ~quantify model relation states =
    let pairs=Array.to_list model.fields |> List.concat_map(fun fld->List.combine (Array.to_list fld.current) (Array.to_list fld.next)) in
    quantify (VarsSet.from_list(List.map snd pairs)) relation (rename_variables (VarsMap.from_list pairs) states)
  let post_simple states update=update.assigned &&& and_exists(VarsSet.from_list update.overwritten)states update.condition
  let pre_simple states update=update.condition &&& and_exists(VarsSet.from_list update.overwritten)states update.assigned
  let remap map states=if VarsMap.is_empty map then states else rename_variables map states
  let post_relation movement relation states =
    if equals states f then f else
    let framed=remap movement.enter_source states in
    and_exists_flip movement.source movement.leave_target framed (Deferred.force relation)
  let post_mixed (update:mixed_update) relation states =
    if equals states f then f else
    let framed=remap update.movement.enter_source states in
    update.fixed_values &&& and_exists_flip update.project_source update.movement.leave_target
      framed (Deferred.force relation)
  let image ?(guarded=false) model event states =
    model.metrics.images<-model.metrics.images+1;
    let without_overflow ()=
      (if guarded then states else states &&& event.guard) &&& not' event.overflow in
    if equals states f then f else match event.update with
    | Simple update->
      (match model.and_exists_assign with
       | Some project->project (VarsSet.from_list update.overwritten) states update.condition update.assigned
       | None->post_simple states update)
    | _ when Option.is_some model.phase_image->(Option.get model.phase_image) event states
    | Mixed update->
      (* Guards read old values. Project every written source bit before
         installing the constant outputs in the stable frame. *)
      post_mixed update event.relation (without_overflow ())
    | Local_relation movement->
    if model.config.relation="partitioned" then full_image model (full_relation model event) states else
    let states=match model.reduction with
      | None->states
      | Some _->without_overflow () in
    post_relation movement event.relation states
  let preimage_with ~quantify ~quantify_flip ?source model event states =
    model.metrics.preimages<-model.metrics.preimages+1;
    if equals states f then f else match source,event.update with
    | _,Mixed update->
      let guard=event.guard &&& not' event.overflow in
      let guard=match source with Some s->s &&& guard | None->guard in
      if equals guard f then f else
      (* The target must match the constants before their bits are removed. *)
      let target=quantify update.project_target states update.fixed_values in
      let target=remap update.movement.enter_target target in
      let filtered=target &&& remap update.movement.enter_source guard in
      if equals filtered f then f else
      quantify_flip update.movement.target update.movement.leave_source (Deferred.force event.relation) filtered
    | Some source,Simple update->
      let condition=source &&& update.condition in
      if equals condition f then f else
      condition &&& quantify (VarsSet.from_list update.overwritten) states update.assigned
    | Some source,Local_relation movement when Config.local_relation model.config->
      let guard=source &&& event.guard &&& not' event.overflow in
      if equals guard f then f else
      let target=remap movement.enter_target states in
      let filtered=target &&& remap movement.enter_source guard in
      if equals filtered f then f else
      quantify_flip movement.target movement.leave_source (Deferred.force event.relation) filtered
    | _,Simple update->update.condition &&& quantify (VarsSet.from_list update.overwritten) states update.assigned
    | _,Local_relation movement->
    if model.config.relation="partitioned" then full_preimage ~quantify model (full_relation model event) states else
    let predecessors=quantify_flip movement.target movement.leave_source (Deferred.force event.relation)
      (remap movement.enter_target states) in
    match model.reduction with
    | None->predecessors
    | Some _->predecessors &&& event.guard &&& not' event.overflow
  let preimage ?source model event states =
    preimage_with ~quantify:and_exists ~quantify_flip:and_exists_flip ?source model event states

  (* Transitions with the same exact P/T delta have the same encoded
     assignment. For local relations, factor that assignment once and OR the
     valid enabling guards. Keep original events separately for fireability
     predicates and witness reconstruction. *)
  let fuse_preimage_effects ~check net events =
    let transition_by_id=Hashtbl.create(Array.length net.Petri.transitions) in
    Array.iter(fun (tr:Petri.transition)->Hashtbl.replace transition_by_id tr.id tr)net.transitions;
    let buckets=Hashtbl.create 128 and order=ref [] in
    Array.iteri(fun i (event:event)->
      check();
      match event.update with
      | Local_relation movement->
        let tr=Hashtbl.find transition_by_id event.id in
        let key=(List.sort compare tr.delta,List.sort_uniq Int.compare event.affected,movement) in
        (match Hashtbl.find_opt buckets key with
         | None->Hashtbl.add buckets key (i,[i,event]);order:=key::!order
         | Some(first,peers)->Hashtbl.replace buckets key (first,(i,event)::peers))
      | Simple _ | Mixed _->())events;
    let replacement=Hashtbl.create(Hashtbl.length buckets) in
    let removed=Array.make(Array.length events)false and families=ref 0 and transitions=ref 0 in
    List.iter(fun key->
      let first,peers=Hashtbl.find buckets key in
      match List.rev peers with
      | _::_::_ as peers->
        let representative=snd(List.hd peers) in
        let enabled=List.map(fun (_, (event:event))->event.guard &&& not' event.overflow)peers |> any in
        let read_support=List.concat_map(fun (_, (event:event))->event.read_support)peers
          |> List.sort_uniq Int.compare in
        let provenance=List.concat_map(fun (_,event)->event.provenance)peers in
        let combined={representative with guard=enabled;overflow=f;read_support;provenance} in
        Hashtbl.add replacement first combined;
        List.iter(fun (index,_)->if index<>first then removed.(index)<-true)peers;
        incr families;transitions:= !transitions+List.length peers
      | _->())(List.rev !order);
    let fused=Array.to_list(Array.mapi(fun i event->
      if removed.(i) then None else Some(Option.value ~default:event(Hashtbl.find_opt replacement i)))events)
      |> List.filter_map Fun.id |> Array.of_list in
    fused,{before=Array.length events;after=Array.length fused;families= !families;fused_transitions= !transitions}
  type bfs_timing={name:string;mutable calls:int;mutable seconds:float}
  type bfs_profile={and_exists:bfs_timing;unions:bfs_timing;overflow_checks:bfs_timing;
                    local_images:bfs_timing;global_images:bfs_timing;same_write_images:bfs_timing;
                    block_powers:bfs_timing;suffix_saturation:bfs_timing;
                    rename:bfs_timing;domain_filter:bfs_timing;frontier_filter:bfs_timing;
                    guards:bfs_timing;frontier_probe:bfs_timing;overflow_intersections:bfs_timing;
                    overflow_planning:bfs_timing;overflow_witness:bfs_timing;
                    mutable active_stack:(string * float) list;mutable active_predicate:string option;
                    mutable active_image:string option;
                    started:float;mutable next_sample:float;sample:(string * Yojson.Safe.t) list -> unit}
  let create_bfs_profile sample =
    let counter name={name;calls=0;seconds=0.} in
    let started=Unix.gettimeofday() in
    {and_exists=counter "and_exists";unions=counter "unions";overflow_checks=counter "overflow";
     local_images=counter "local_images";global_images=counter "global_images";
     same_write_images=counter "same_write_images";
     block_powers=counter "block_powers";
     suffix_saturation=counter "suffix_saturation";
     rename=counter "rename";domain_filter=counter "domain_filter";frontier_filter=counter "frontier_filter";
     guards=counter "guards";frontier_probe=counter "frontier_probe";
     overflow_intersections=counter "overflow_intersections";
     overflow_planning=counter "overflow_planning";overflow_witness=counter "overflow_witness";
     active_stack=[];active_predicate=None;active_image=None;
     started;next_sample=started;sample}
  let rename_calls profile = profile.rename.calls

  let sample_bfs_profile ?active profile now =
    let json c=c.name,`Assoc["calls",`Int c.calls;"seconds",`Float c.seconds] in
    profile.next_sample<-now+.5.;
    let active=match active,profile.active_stack with
      | Some name,_->`String name | None,(name,_)::_->`String name | _->`Null in
    let stack=List.map(fun (name,start)->`Assoc["operation",`String name;"seconds",`Float(now-.start)])
      profile.active_stack in
    let predicate=Option.fold ~none:`Null ~some:(fun name->`String name)profile.active_predicate in
    let image=Option.fold ~none:`Null ~some:(fun name->`String name)profile.active_image in
    profile.sample (("profiled_seconds",`Float(now-.profile.started))::("active_operation",active)::
      ("active_operations",`List stack)::("active_overflow_predicate",predicate)::("active_image_transition",image)::
      List.map json [profile.and_exists;profile.unions;profile.overflow_checks;
                     profile.rename;profile.domain_filter;profile.frontier_filter;
                     profile.local_images;profile.global_images;profile.same_write_images;profile.block_powers;
                     profile.suffix_saturation;profile.overflow_intersections;profile.overflow_planning;profile.overflow_witness;
                     profile.guards;profile.frontier_probe])
  let sample_bfs_profile_if_due profile =
    let now=Unix.gettimeofday() in
    if now>=profile.next_sample then sample_bfs_profile profile now

  let measure_bfs profile select f =
    match profile with None->f ()
    | Some profile->
      let counter=select profile in
      let start=Unix.gettimeofday() in
      let previous=profile.active_stack in
      profile.active_stack<-(counter.name,start)::previous;
      counter.calls<-counter.calls+1;
      Fun.protect ~finally:(fun()->
        counter.seconds<-counter.seconds+.(Unix.gettimeofday()-.start);
        profile.active_stack<-previous;
        sample_bfs_profile_if_due profile) (fun()->
        sample_bfs_profile_if_due profile;f ())
  let grouped ?(combine=any) group fn events =
    let rec loop acc batch n = function
      | []->combine(List.rev(if batch=[] then acc else combine batch::acc))
      | x::xs->let batch=fn x::batch in
        if n+1=group then loop(combine batch::acc) [] 0 xs else loop acc batch (n+1) xs in
    loop [] [] 0 events
  let observe model states=if model.config.diagnostics then begin
    let started=Unix.gettimeofday() in
    let nodes=count_nodes states in
    model.metrics.node_seconds<-model.metrics.node_seconds+.Unix.gettimeofday()-.started;
    model.metrics.peak_nodes<-max nodes model.metrics.peak_nodes
  end
  let planned_and_exists ?profile profile_select variables left right =
    measure_bfs profile profile_select (fun()->and_exists variables left right)
  let forward_partition ?(flip=true) ?profile states partition =
    let active=ref states in
    Array.iteri(fun step factor_index->
      let factor,_=partition.factors.(factor_index) in
      active:=planned_and_exists ?profile (fun p->p.and_exists)
        (VarsSet.from_list(Symbolic_plan.Int_set.elements partition.schedule.quantify_after.(step))) !active (Deferred.force factor)
    )partition.schedule.order;
    measure_bfs profile (fun p->p.and_exists) (fun()->
      let quantified=VarsSet.from_list(Symbolic_plan.Int_set.elements partition.schedule.final_quantify) in
      if flip then and_exists_flip quantified partition.movement.leave_target !active t
      else and_exists quantified !active t)
  let backward_partition ~check ~quantify states partition =
    let factors=Array.mapi(fun i (_,support)->{Symbolic_plan.label="pre-"^string_of_int i;
      support=VarsSet.elements support})partition.factors in
    let schedule=Symbolic_plan.order_factors ~quantify:(VarsSet.elements partition.movement.target) factors in
    let active=ref states in
    Array.iteri(fun step factor_index->
      check();
      let factor,_=partition.factors.(factor_index) in
      active:=quantify (VarsSet.from_list(Symbolic_plan.Int_set.elements schedule.quantify_after.(step))) !active (Deferred.force factor)
    )schedule.order;
    quantify (VarsSet.from_list(Symbolic_plan.Int_set.elements schedule.final_quantify)) !active t
  let post_valid ?profile ?group_guards ?(check=ignore) ?(on_image=fun _ _->()) model states=
    let combine relations=check();measure_bfs profile (fun p->p.unions) (fun()->any relations) in
    let skip count=
      model.metrics.skipped_images<-model.metrics.skipped_images+count;
      f in
    let local_image event source guarded=
      check();
      let out=measure_bfs profile (fun p->p.local_images)
          (fun()->image ~guarded model event source) in
      on_image event out;
      observe model out;out in
    let guard f=check();measure_bfs profile (fun p->p.guards) f in
    let local_group index group=
      match group_guards with
      | None->grouped ~combine model.config.group
          (fun event->local_image event states false) (Array.to_list group)
      | Some guards->
        (* A group is a disjunction, and each surviving event still sees the
           whole part of the frontier where it can fire. *)
        if equals f (guard (fun()->states &&& Deferred.force guards.(index))) then skip (Array.length group)
        else grouped ~combine model.config.group (fun event->
          let enabled=guard (fun()->states &&& event.guard) in
          if equals f enabled then skip 1 else local_image event enabled true)
          (Array.to_list group) in
    let result=match model.relation_partitions with
    | Some partitions->
      let shared_frame=model.config.relation="groups-fixed-mask" in
      let rename movement states=
        measure_bfs profile (fun p->p.rename) (fun()->remap movement.leave_target states) in
      let successors=grouped ~combine model.config.group (fun partition->
        model.metrics.images<-model.metrics.images+1;
        let out=forward_partition ~flip:(not shared_frame) ?profile states partition in
        observe model out;out) partitions in
      (* A common target frame makes renaming distribute over the union. *)
      (match partitions with
       | partition::_ when shared_frame->rename partition.movement successors
       | _->successors)
    | None when model.config.relation="global"->begin
      model.metrics.images<-model.metrics.images+1;
      measure_bfs profile (fun p->p.global_images) (fun()->full_image model (Deferred.force model.global) states)
    end
    | None->combine(Array.to_list(Array.mapi local_group model.event_groups)) in
    observe model result;result
  let post ?profile ?group_guards ?check model states=
    let filter states=measure_bfs profile (fun p->p.domain_filter) (fun()->states &&& domain model) in
    filter(post_valid ?profile ?group_guards ?check model (filter states))
  type preimage_progress = {
    mutable groups : (((unit -> unit) -> B.t) * (unit -> int)) list;
    mutable partial : B.t;
    finish : B.t -> B.t;
  }

  let preimage_retained_roots progress =
    1+List.fold_left(fun total (_,count)->total+count())0 progress.groups

  let start_preimage ?source ?events ?and_exists_bounded model states =
    let universe=domain model in
    let states=states &&& universe in
    let quantify_for_group run =
      let work=ref 1_000_000 and depth=ref 5 and alternative=ref false in
      let completed=ref [] in
      let execute check =
        match and_exists_bounded with
        | None->run check and_exists and_exists_flip
        | Some bounded->
          let quantify variables left right =
            let left,right=if !alternative then right,left else left,right in
            let rec split remaining piece bits =
              check();
              if equals piece f then f else
              match List.find_map(fun (mask,a,b,value)->
                if VarsSet.equal mask variables && equals left a && equals piece b then Some value else None)
                !completed with
              | Some result->result
              | None->
                match bounded ~work:100_000 variables left piece with
                | Some result->
                  let retained=if List.mem model.config.exam ["CTLCardinality";"CTLFireability"] then 8 else 32 in
                  if remaining< !depth && List.length !completed<retained then
                    completed:=(variables,left,piece,result)::!completed;
                  result
                | None->
                (match remaining,bits with
                 | 0,_ | _,[] ->
                   (match bounded ~work:!work variables left piece with
                    | Some result->result
                    | None->
                      if !work<8_000_000 then work:= !work*2
                      else begin depth:=min 12 (!depth+2);alternative:=not !alternative end;
                      raise(Property_schedule.Slice Property_schedule.Work))
                 | depth,bit::rest->
                   let present=piece &&& asserttrue bit and absent=piece &&& assertfalse bit in
                   if equals present f then split depth absent rest
                   else if equals absent f then split depth present rest
                   else split (depth-1) present rest ||| split (depth-1) absent rest) in
            let bits=List.rev_append (VarsSet.elements variables) (List.rev model.vars) in
            split !depth right bits in
          let quantify_flip variables rename left right =
            rename_variables rename (quantify variables left right) in
          run check quantify quantify_flip in
      execute,(fun ()->3*List.length !completed) in
    let group_events events =
      let size=max 1 model.config.group and length=Array.length events in
      List.init ((length+size-1)/size)(fun group->quantify_for_group (fun check quantify quantify_flip->
        let start=group*size in
        any(List.init (min size (length-start))(fun offset->
          check();
          preimage_with ~quantify ~quantify_flip ?source model events.(start+offset) states)))) in
    let groups=match events,model.relation_partitions with
    | Some events,_->group_events events
    | None,Some partitions->List.map(fun partition->quantify_for_group (fun check quantify _->
        check();
        model.metrics.preimages<-model.metrics.preimages+1;
        let target=remap partition.movement.enter_target states in
        backward_partition ~check ~quantify target partition))partitions
    | None,None when model.config.relation="global"->[quantify_for_group (fun check quantify _->
      check();
      model.metrics.preimages<-model.metrics.preimages+1;
      full_preimage ~quantify model (Deferred.force model.global) states)]
    | None,None->group_events model.preimage_events in
    let finish predecessors=
      let predecessors=universe &&& predecessors in
      match source with
      | Some guard when not(Config.local_relation model.config)->guard &&& predecessors
      | _->predecessors in
    {groups;partial=f;finish}

  let resume_preimage ~check progress =
    let rec run () =
      check();
      match progress.groups with
      | []->progress.finish progress.partial
      | (group,_)::rest->
        let partial=progress.partial ||| group check in
        progress.partial<-partial;
        progress.groups<-rest;
        run () in
    run ()

  let pre ?source ?and_exists_bounded ?(check=ignore) model states =
    resume_preimage ~check (start_preimage ?source ?and_exists_bounded model states)
  let deadlocks ?(check=(fun()->())) model reached=
    (* Intersect with the reached set before combining guards. Constructing the
       union over the whole encoded domain can dwarf the reachable graph. *)
    let remaining=ref reached and i=ref 0 in
    while !i<Array.length model.explore_events && not(equals !remaining f) do
      check(); remaining:= !remaining &&& not' model.explore_events.(!i).guard; incr i
    done;
    !remaining
  let decode model assignment=Array.mapi(fun i _->
    Array.fold_left(fun n (bit,predicate)->if fetch assignment predicate then Z.add n(Z.shift_left Z.one bit) else n)Z.zero
      (Array.mapi(fun bit predicate->bit,predicate)(token_bits model i)))model.fields
  let overflow_intersection ?profile ?intersects label states predicate =
    let compute ()=match intersects with
      | Some test when not(test states predicate)->f
      | _->states &&& predicate in
    match profile with
    | None->compute ()
    | Some p->
      let previous=p.active_predicate in
      p.active_predicate<-Some label;
      Fun.protect ~finally:(fun()->p.active_predicate<-previous) (fun()->
        measure_bfs profile (fun p->p.overflow_intersections) compute)

  let check_event_overflow ?profile ?intersects ?on_bound_exceeded model states event =
    if not(equals f event.overflow) then begin
      model.metrics.overflow_predicates<-model.metrics.overflow_predicates+1;
      let bad=overflow_intersection ?profile ?intersects event.id states event.overflow in
      if not(equals f bad) then measure_bfs profile (fun p->p.overflow_witness) (fun()->
        let exception Found of (int * bool) list in
        let assignment=try iter(fun bindings->raise(Found bindings))model.vars bad;None with Found bindings->Some bindings in
        let assignment=match assignment with Some a->a | None->Status.fail Internal_error "overflow predicate has no witness" in
        let marking=decode model(fun variable->List.assoc variable assignment) in
        let transition=Petri.transition model.net event.id in
        let successor=Petri.fire transition marking in
        let violations=Array.to_list(Array.mapi(fun place required->
          if Z.gt required model.bounds.(place) then Some Bound.{place;previous=model.bounds.(place);required;certified=model.certified.(place)} else None)successor)
          |> List.filter_map Fun.id in
        if violations=[] then Status.fail Internal_error "overflow witness does not exceed any place bound";
        match on_bound_exceeded with
        | Some callback->callback Bound.{transition=event.id;variables=Some model.required_variables;violations}
        | None->Status.fail Bound_exceeded "enabled firing leaves the encoded domain")
    end

  let check_overflow ?(check=ignore) ?profile ?intersects ?on_bound_exceeded model states =
    if not(equals f states) then
      Array.iter(fun event->
        if not(equals f event.overflow) then begin
          check();check_event_overflow ?profile ?intersects ?on_bound_exceeded model states event
        end)model.explore_events

  let overflow_after_image ~check ?profile ?intersects ?on_bound_exceeded model =
    let readers=Hashtbl.create 32 in
    Array.iteri(fun i event->
        check();
        if not(equals f event.overflow) then
          List.iter(fun variable->
              Hashtbl.replace readers variable
                ((i,event)::Option.value ~default:[] (Hashtbl.find_opt readers variable)))
            event.read_support)model.explore_events;
    let seen=Array.make (Array.length model.explore_events) 0 and stamp=ref 0 in
    let plans=Hashtbl.create 32 in
    let prepare ~shortcut event =
      incr stamp;
      let candidates=List.concat_map(fun variable->
        List.filter_map(fun (i,reader)->
          if seen.(i)= !stamp then None else begin
            seen.(i)<- !stamp;Some reader
          end)(Option.value ~default:[] (Hashtbl.find_opt readers variable)))event.write_set in
      let small bdd=count_nodes bdd<=256 in
      let classify=match event.update with
        | Simple update when not shortcut && small update.condition && small update.assigned->
          let written=VarsSet.from_list update.overwritten in
          fun reader->
            check();
            if not(small reader.overflow) then Some(reader,reader.overflow)
            else begin
              (* The assignment fixes the overwritten bits. On a successor,
                 the residual predicate is equivalent to the original one.
                 Its preimage must also be able to hold on a safe source. *)
              let residual=and_exists written update.assigned reader.overflow in
              if equals residual f ||
                 equals f (update.condition &&& residual &&& not' reader.overflow)
              then begin
                model.metrics.overflow_static_pruned<-model.metrics.overflow_static_pruned+1;
                None
              end else Some(reader,residual)
            end
        | _->fun reader->Some(reader,reader.overflow) in
      let candidates=List.filter_map classify candidates in
      (* Reuse small unions of residual guards. Only a positive result needs
         the original transition predicate to recover an overflow witness. *)
      let rec batch acc predicate members count = function
        | []->List.rev(if members=[] then acc else (predicate,members)::acc)
        | (reader,guard)::rest ->
          check();
          if members=[] then batch acc guard [reader] 1 rest
          else if count>=8 || not(small predicate && small guard) then
            batch ((predicate,members)::acc) guard [reader] 1 rest
          else
            let joined=predicate ||| guard in
            if small joined then batch acc joined (reader::members) (count+1) rest
            else batch ((predicate,members)::acc) guard [reader] 1 rest in
      batch [] f [] 0 candidates in
    fun ?(shortcut=false) event successor->
      if not(equals f successor) then begin
        let key=event.id,shortcut in
        let plan=match Hashtbl.find_opt plans key with
          | Some plan->plan
          | None->
            let plan=measure_bfs profile (fun p->p.overflow_planning) (fun()->prepare ~shortcut event) in
            Hashtbl.add plans key plan;plan in
        List.iter(fun (predicate,readers)->
          check();
          match readers with
          | [reader] when equals predicate reader.overflow->
            check_event_overflow ?profile ?intersects ?on_bound_exceeded model successor reader
          | _->
            model.metrics.overflow_predicates<-model.metrics.overflow_predicates+1;
            let label=String.concat "," (List.map(fun reader->reader.id)readers) in
            let bad=overflow_intersection ?profile ?intersects label successor predicate in
            if not(equals f bad) then
              List.iter(check_event_overflow ?profile ?intersects ?on_bound_exceeded model bad)readers)plan
      end
  let chunks size events =
    let rec loop offset acc=if offset>=Array.length events then Array.of_list(List.rev acc) else
      let count=min size(Array.length events-offset) in loop(offset+count)(Array.sub events offset count::acc) in loop 0 []
  let overlap_groups ~check ~variables ~limit events =
    let count=Array.length events in
    let readers=Array.make variables [] and writers=Array.make variables [] in
    let read_only=Array.mapi(fun i event->
      let reads=List.filter(fun v->not(List.mem v event.write_set))event.read_support in
      List.iter(fun v->readers.(v)<-i::readers.(v))reads;
      List.iter(fun v->writers.(v)<-i::writers.(v))event.write_set;
      reads)events in
    let used=Array.make count false and score=Array.make count 0 in
    let group seed =
      let candidates=ref [] in
      let add_score weight i=
        if not used.(i) then begin
          if score.(i)=0 then candidates:=i::!candidates;
          score.(i)<-score.(i)+weight
        end in
      let rec grow remaining members i=
        check();
        used.(i)<-true;
        let event=events.(i) in
        let members=event::members in
        if remaining=1 then members else begin
          (* Score each shared write/write bit twice and each write/read bit once.
             The configured event order breaks ties. *)
          List.iter(fun v->
            List.iter(add_score 1)readers.(v);
            List.iter(add_score 2)writers.(v))event.write_set;
          List.iter(fun v->List.iter(add_score 1)writers.(v))read_only.(i);
          let best=List.fold_left(fun best k->
            if used.(k) then best
            else if best<0 || score.(k)>score.(best) || (score.(k)=score.(best) && k<best) then k
            else best)(-1)!candidates in
          if best<0 then members else grow (remaining-1) members best
        end in
      let members=grow limit [] seed in
      List.iter(fun i->score.(i)<-0)!candidates;
      Array.of_list(List.rev members) in
    let groups=ref [] in
    Array.iteri(fun i _->if not used.(i) then groups:=group i::!groups)events;
    Array.of_list(List.rev !groups)
  type transition_family={members:int array;place_groups:int array array;options:int array array;contract:Transform_contract.t}
  let transition_families ~check model events =
    let transition_by_id=Hashtbl.create(Array.length model.net.transitions) in
    let transition_index=Hashtbl.create(Array.length model.net.transitions) in
    Array.iteri(fun i (tr:Petri.transition)->Hashtbl.replace transition_by_id tr.id tr;Hashtbl.replace transition_index tr.id i)model.net.transitions;
    let arc_key arcs=List.sort compare arcs |> List.map(fun(i,n)->string_of_int i^":"^Z.to_string n)
      |> String.concat ";" in
    let by_post=Hashtbl.create 32 and post_order=ref [] in
    Array.iteri(fun event_index event->
      check();
      match Hashtbl.find_opt transition_by_id event.id with
      | None->()
      | Some tr->
        let key=arc_key tr.post in
        if not(Hashtbl.mem by_post key) then post_order:=key::!post_order;
        Hashtbl.replace by_post key (event_index::Option.value ~default:[](Hashtbl.find_opt by_post key))
    )events;
    let families=ref [] in
    List.iter(fun post->
      let members=Array.of_list(Hashtbl.find by_post post) in
      (* Small groups do not amortize the cost of detecting a product. *)
      if Array.length members>=16 then begin
        let transitions=Array.map(fun i->Hashtbl.find transition_by_id events.(i).id)members in
        let places=Array.to_list(Array.map(fun (tr:Petri.transition)->List.map fst tr.pre)transitions)
          |> List.concat |> List.sort_uniq Int.compare |> Array.of_list in
        let place_index=Hashtbl.create(Array.length places) in
        Array.iteri(fun i place->Hashtbl.add place_index place i)places;
        let rows=Array.map(fun (tr:Petri.transition)->
          let values=Array.make(Array.length places)Z.zero in
          List.iter(fun(p,n)->values.(Hashtbl.find place_index p)<-n)tr.pre;
          values)transitions in
        let signature row=Array.to_list row |> List.map Z.to_string |> String.concat "," in
        let representatives=Hashtbl.create(Array.length rows) and unique_rows=ref [] in
        Array.iteri(fun i row->let key=signature row in
          if not(Hashtbl.mem representatives key) then begin
            Hashtbl.add representatives key i;
            unique_rows:=(i,row)::!unique_rows
          end)rows;
        let unique_rows=Array.of_list(List.rev !unique_rows) in
        let dimensions=Array.length places and row_count=Array.length unique_rows in
        if row_count>=16 then begin
          let domains=Array.init dimensions(fun col->
            let values=Hashtbl.create 4 in
            Array.iter(fun (_,row)->Hashtbl.replace values (Z.to_string row.(col)) ())unique_rows;
            Hashtbl.length values) in
          let parent=Array.init dimensions Fun.id in
          let rec root i=if parent.(i)=i then i else begin parent.(i)<-root parent.(i);parent.(i) end in
          let union i j=let a=root i and b=root j in if a<>b then parent.(b)<-a in
          let variable=Array.to_list(Array.init dimensions Fun.id)
            |> List.filter(fun i->domains.(i)>1) |> Array.of_list in
          Array.iteri(fun vi i->
            for vj=vi+1 to Array.length variable-1 do
              check();
              let j=variable.(vj) and pairs=Hashtbl.create 16 in
              Array.iter(fun (_,row)->Hashtbl.replace pairs (Z.to_string row.(i)^"/"^Z.to_string row.(j)) ())unique_rows;
              if Hashtbl.length pairs < domains.(i)*domains.(j) then union i j
            done
          )variable;
          let components=Hashtbl.create 16 in
          Array.iter(fun i->let r=root i in
            Hashtbl.replace components r (i::Option.value ~default:[](Hashtbl.find_opt components r)))variable;
          let groups=Hashtbl.fold(fun _ xs acc->Array.of_list(List.sort Int.compare xs)::acc)components []
            |> List.sort(fun a b->Int.compare a.(0) b.(0)) |> Array.of_list in
          let option_indices=Array.map(fun group->
            let seen=Hashtbl.create 8 and options=ref [] in
            Array.iter(fun (row_index,row)->
              let key=Array.to_list group |> List.map(fun i->Z.to_string row.(i)) |> String.concat "," in
              if not(Hashtbl.mem seen key) then begin
                Hashtbl.add seen key ();
                options:=row_index::!options
              end)unique_rows;
            Array.of_list(List.rev !options))groups in
          let product=ref 1 in
          Array.iter(fun options->
            if Array.length options=0 || !product>row_count/Array.length options then product:=row_count+1
            else product:= !product*Array.length options)option_indices;
          (* Pairwise dependencies propose the factors; exact cardinality
             certifies that their product is the complete observed family. *)
          if Array.length groups>=2 && !product=row_count then begin
            let option_events=Array.map(fun choices->Array.map(fun row_index->members.(fst unique_rows.(row_index)))choices)option_indices in
            let members=Array.to_list members |> List.sort_uniq Int.compare |> Array.of_list in
            let transition_ids=Array.to_list members |> List.map(fun i->events.(i).id) in
            let contract=Transform_contract.make ~name:"cartesian-transition-family"
              ~guarantee:Transform_contract.Exact_transition_relation ~provenance:transition_ids
              ~before:["transitions",Array.length members]
              ~after:["factors",Array.length groups] () in
            families:={members;place_groups=Array.map(fun group->Array.map(fun i->places.(i))group)groups;
              options=option_events;contract}::!families
          end
        end
      end
    )(List.rev !post_order);
    List.rev !families

  let build_relation_partitions ~check model events =
    let target=Array.fold_left(fun map field->
      List.fold_left(fun map (v,w)->VarsMap.add v w map)map(field_pairs field))
      VarsMap.empty model.fields in
    let pairs vars=List.map(fun v->v,VarsMap.find v target)(VarsSet.elements vars) in
    let identity vars=all(List.map(fun (v,w)->equal_var v w)(pairs vars)) in
    let place_mask places=Array.fold_left(fun mask place->
      let source=model.place_support.(place) in
      let target=List.map(fun v->Option.value ~default:v (VarsMap.find_opt v target))source in
      VarsSet.union mask (VarsSet.from_list(source @ target)))
      VarsSet.empty places in
    let transition_by_id=Hashtbl.create(Array.length model.net.transitions) in
    let transition_index=Hashtbl.create(Array.length model.net.transitions) in
    Array.iteri(fun i (tr:Petri.transition)->Hashtbl.replace transition_by_id tr.id tr;
      Hashtbl.replace transition_index tr.id i)model.net.transitions;
    let support_with_targets source =
      let source=VarsSet.from_list source in
      VarsSet.union source (VarsSet.from_list(List.filter_map(fun v->VarsMap.find_opt v target)(VarsSet.elements source))) in
    let budget=Planner_budget.create ~timeout:model.config.timeout in
    let cache_key expression=Digest.to_hex(Digest.string(Dependency.version (Option.get model.dependency)^":"^
      model.config.relation^":"^Yojson.Safe.to_string(Symbolic_plan.relation_to_json expression))) in
    let families=if model.config.relation="partitioned" then
      try
        let within_budget ()=check();Planner_budget.check budget in
        within_budget();
        let found=transition_families ~check:within_budget model events
          |> List.sort(fun left right->Int.compare(Array.length right.members)(Array.length left.members)) in
        within_budget();List.filteri(fun i _->i<32)found
      with Planner_budget.Exhausted->model.metrics.planning_budget_exhausted<-true;[]
    else [] in
    model.metrics.planning_budget_seconds<-Planner_budget.limit budget;
    let build_family family =
      check();
      let peer_array=events in
      let varying=Array.to_list family.place_groups |> List.concat_map Array.to_list in
      let variable_set=List.sort_uniq Int.compare varying in
      let all_places=Array.to_list family.members |> List.concat_map(fun i->
        let tr=Hashtbl.find transition_by_id peer_array.(i).id in
        List.map fst tr.pre @ List.map fst tr.post) |> List.sort_uniq Int.compare in
      let common=List.filter(fun place->not(List.mem place variable_set))all_places |> Array.of_list in
      let masks=Array.map place_mask family.place_groups in
      let choice_places=Array.to_list family.place_groups |> List.concat_map Array.to_list
        |> List.sort_uniq Int.compare |> Array.of_list in
      let choice_masks=Array.map(fun place->place_mask [|place|])choice_places in
      let common_mask=place_mask common in
      let represented=Array.for_all(fun group->Array.for_all(fun place->
        model.place_support.(place)<>[])group)family.place_groups in
      let independent=ref represented in
      for i=0 to Array.length choice_masks-1 do
        let mask=choice_masks.(i) in
        if VarsSet.cardinal(VarsSet.union mask common_mask)<
           VarsSet.cardinal mask+VarsSet.cardinal common_mask then independent:=false;
        for j=0 to i-1 do
          let left=choice_masks.(i) and right=choice_masks.(j) in
          if VarsSet.cardinal(VarsSet.union left right)<VarsSet.cardinal left+VarsSet.cardinal right
          then independent:=false
        done
      done;
      let written=Array.fold_left(fun written i->
        List.fold_left(fun written v->VarsSet.add v written)written peer_array.(i).write_set)
        VarsSet.empty family.members in
      let independent= !independent && Array.for_all(fun i->match peer_array.(i).update with
        | Simple _->false | Local_relation _ | Mixed _->true)family.members in
      if not independent then None else begin
        let factors=Array.mapi(fun group options->
          let quantified=Array.fold_left(fun mask (i,vars)->
            if i=group then mask else VarsSet.union mask vars)
            VarsSet.empty (Array.mapi(fun i mask->i,mask)masks) in
          let support=VarsSet.union common_mask masks.(group) in
          let root=defer(fun ()->any(Array.to_list options |> List.map(fun event_index->
            check();
            let event=peer_array.(event_index) in
            let branch=Deferred.force event.relation &&& identity(VarsSet.diff written (VarsSet.from_list event.write_set)) in
            and_exists quantified t branch))) in
          root,support)family.options in
        model.metrics.factored_families<-model.metrics.factored_families+1;
        model.metrics.factored_transitions<-model.metrics.factored_transitions+Array.length family.members;
        model.metrics.factored_factors<-model.metrics.factored_factors+Array.length family.place_groups;
        model.metrics.transform_certificates<-family.contract::model.metrics.transform_certificates;
        let schedule=Symbolic_plan.order_factors
          ~quantify:(VarsSet.elements written) (Array.map(fun (_,support)->
            {Symbolic_plan.label="family";support=VarsSet.elements support})factors) in
        let expression=Symbolic_plan.Product(Array.to_list(Array.map(fun options->
          Symbolic_plan.Union(Array.to_list(Array.map(fun event_index->Symbolic_plan.Event(peer_array.(event_index).id))options)))family.options)) in
        Some({movement=paired_transfer(pairs written);factors;written;
          relation=defer(fun ()->all(Array.to_list(Array.map(fun(root,_)->Deferred.force root)factors)));schedule;
          expression;state_plan=Symbolic_plan.Apply(expression,Symbolic_plan.Initial);cache_key=cache_key expression},schedule)
      end in
    let timing_start=Unix.gettimeofday() in
    let factored,used=if model.config.relation="partitioned" then begin
      let used=Array.make(Array.length events)false and plans=ref [] in
      List.iter(fun family->match build_family family with
        | None->()
        | Some(plan,schedule)->
          Array.iter(fun i->used.(i)<-true)family.members;
          plans:=(plan,schedule)::!plans)families;
      List.rev !plans,used
    end else [],Array.make(Array.length events)false in
    let make_union_partition peers =
      let peers=Array.of_list peers in
      let written=Array.fold_left(fun written (event:event)->
        List.fold_left(fun written v->VarsSet.add v written)written event.write_set)VarsSet.empty peers in
      let root=defer(fun ()->any(Array.to_list peers |> List.map(fun (event:event)->
        check();Deferred.force event.relation &&& identity(VarsSet.diff written (VarsSet.from_list event.write_set))))) in
      let support=Array.fold_left(fun support (event:event)->
        VarsSet.union support (VarsSet.from_list event.read_support))written peers
        |> fun support->VarsSet.union support (support_with_targets (VarsSet.elements written)) in
      let factors=[|root,support|] in
      let schedule=Symbolic_plan.order_factors ~quantify:(VarsSet.elements written)
        [|{Symbolic_plan.label="transition-union";support=VarsSet.elements support}|] in
      let expression=Symbolic_plan.Union(Array.to_list(Array.map(fun event->Symbolic_plan.Event event.id)peers)) in
      {movement=paired_transfer(pairs written);factors;written;relation=root;schedule;
        expression;state_plan=Symbolic_plan.Apply(expression,Symbolic_plan.Initial);cache_key=cache_key expression} in
    let residual=Array.to_list(Array.mapi(fun i event->if used.(i) then None else Some event)events)
      |> List.filter_map Fun.id in
    let partitions=if model.config.relation="partitioned" then begin
      let available=max 1 (64-List.length factored) in
      let chunk_size=max 1 ((List.length residual+available-1)/available) in
      let dependency_support event=match model.dependency with
        | None->List.sort_uniq Int.compare(event.read_support@event.write_set)
        | Some dependencies->(Dependency.transition dependencies (Hashtbl.find transition_index event.id)).support in
      let ordered=List.sort(fun a b->
        let sa=List.length(dependency_support a) and sb=List.length(dependency_support b) in
        let c=Int.compare sb sa in if c=0 then String.compare a.id b.id else c)residual in
      let groups=Array.make available [] and supports=Array.make available VarsSet.empty
        and sizes=Array.make available 0 in
      List.iter(fun event->
        check();
        let candidates=List.init available Fun.id |> List.filter(fun i->sizes.(i)<chunk_size) in
        let best=List.fold_left(fun best i->match best with
          | None->Some i
          | Some previous->
            let support=VarsSet.from_list(dependency_support event) in
            let score i=VarsSet.cardinal(VarsSet.diff support supports.(i)),sizes.(i),i in
            if score i<score previous then Some i else best)None candidates |> Option.get in
        let support=VarsSet.from_list(dependency_support event) in
        groups.(best)<-event::groups.(best);supports.(best)<-VarsSet.union supports.(best)support; sizes.(best)<-sizes.(best)+1
      )ordered;
      let residual_plans=Array.to_list(Array.mapi(fun i peers->i,peers)groups)
        |> List.filter_map(fun(_,peers)->if peers=[] then None else Some(make_union_partition(List.rev peers))) in
      (List.map fst factored)@residual_plans
    end else begin
      let by_write=Hashtbl.create 16 and keys=ref [] in
      Array.iter(fun event->
        let key=event.write_set in
        if not(Hashtbl.mem by_write key)then keys:=key::!keys;
        Hashtbl.replace by_write key(event::Option.value ~default:[](Hashtbl.find_opt by_write key)))events;
      let blocks=List.rev !keys |> List.map(fun key->
        let peers=Hashtbl.find by_write key in
        let written=VarsSet.from_list key in
        make_union_partition peers,written,peers) in
      let blocks=if Config.greedy_groups model.config then begin
        let limit=List.length model.vars/model.config.relation_group_divisor in
        (* The cap limits fusion size, not transition coverage: a block which
           is too wide falls back to one exact partition per original event. *)
        List.concat_map(fun(plan,_,peers)->
          let support=Array.fold_left(fun s (_,vars)->VarsSet.union s vars)VarsSet.empty plan.factors in
          if VarsSet.cardinal support<=limit then [plan,plan.written]
          else List.map(fun event->make_union_partition [event],VarsSet.from_list event.write_set)peers)blocks
      end else List.map(fun(plan,written,_)->plan,written)blocks in
      let common=if model.config.relation="groups-fixed-mask" then
        Some (List.fold_left(fun bits((plan:relation_partition),_)->VarsSet.union bits plan.written)VarsSet.empty blocks)
        else None in
      List.map(fun((plan:relation_partition),_)->match common with
        | None->plan
        | Some written->
          let missing=VarsSet.diff written plan.written in
          let identity_factor=defer(fun ()->identity missing) in
          let factors=Array.append plan.factors [|identity_factor,support_with_targets(VarsSet.elements missing)|] in
          let schedule=Symbolic_plan.order_factors ~quantify:(VarsSet.elements written)
            (Array.mapi(fun i (_,support)->{Symbolic_plan.label="fixed-mask-"^string_of_int i;
              support=VarsSet.elements support})factors) in
          let expression=Symbolic_plan.Product[plan.expression;Symbolic_plan.Identity] in
          {movement=paired_transfer(pairs written);factors;
            written;relation=defer(fun ()->all(Array.to_list(Array.map(fun(root,_)->Deferred.force root)factors)));schedule;
            expression;state_plan=Symbolic_plan.Apply(expression,Symbolic_plan.Initial);cache_key=cache_key expression})blocks
    end in
    model.metrics.planning_seconds<-Unix.gettimeofday()-.timing_start;
    partitions

  (* Projection over the written bits distributes over a union of enabling
     conditions. Only the forward images use these events. Named transitions,
     reverse images and overflow witnesses keep their original events. *)
  let fuse_assignments ~check ~within_components events =
    let buckets=Hashtbl.create 128 in
    Array.iteri(fun index event->
      check();
      Option.iter(fun key->
        match Hashtbl.find_opt buckets key with
        | None->Hashtbl.add buckets key (index,[event])
        | Some(first,peers)->Hashtbl.replace buckets key (first,event::peers)
      )(if within_components && event.write_set=[] then None else event.assignment_key)
    )events;
    Array.to_list (Array.mapi(fun index event->
      match event.assignment_key with
      | Some key when not within_components || event.write_set<>[]->
        let first,peers=Hashtbl.find buckets key in
        if index<>first then None else begin
          match peers with
          | [_]->Some event
          | _->
            check();
            let condition=List.rev_map(fun peer->match peer.update with
              | Simple assignment->assignment.condition
              | Mixed _->peer.guard &&& not' peer.overflow
              | Local_relation _->assert false)peers |> any in
            let read_support=List.concat_map(fun peer->peer.read_support)peers |> List.sort_uniq Int.compare in
            let level=List.fold_left(fun level peer->max level peer.level)event.level peers in
            let update=match event.update with
              | Simple update->Simple{update with condition}
              | Mixed _ as update->update
              | Local_relation _->assert false in
            let provenance=List.concat_map(fun peer->peer.provenance)peers in
            Some{event with update;guard=condition;overflow=f;read_support;level;provenance}
        end
      | _->Some event
    )events) |> List.filter_map Fun.id |> Array.of_list

  (* For different fixed outputs with one write mask, preserve the
     guard-to-output association and eliminate the old bits once. The shared
     scratch bits never occur in reached sets or in the original events. *)
  let union_same_write ~check ~first_scratch ~width events =
    let first=Hashtbl.create 32 and groups=Hashtbl.create 32 in
    let unions=ref 0 in
    Array.iteri(fun i event->
      check();
      match event.update with
      | Simple update when update.overwritten<>[] && List.length update.overwritten<=width->
        let written=update.overwritten in
        if not(Hashtbl.mem first written) then Hashtbl.add first written i;
        let previous=Option.value ~default:[](Hashtbl.find_opt groups written) in
        Hashtbl.replace groups written (event::previous)
      | _->())events;
    let union written peers =
      if Array.length peers=1 then peers.(0) else begin
        incr unions;
        let representative=peers.(0) in
        let written_bits=VarsSet.from_list written in
        let source_map=ref [] and target_map=ref [] and pairs=ref [] in
        let offset=ref 0 in
        for v=0 to first_scratch-1 do
          let source=v+ !offset in
          let target=if VarsSet.mem v written_bits then begin
            incr offset;
            pairs:=(source,source+1)::!pairs;
            source+1
          end else source in
          if source<>v then source_map:=(v,source)::!source_map;
          if target<>v then target_map:=(v,target)::!target_map
        done;
        (* Table renaming preserves the order of the surviving variables.
           Place each temporary beside its old bit in this local frame. *)
        let movement=transfer ~source_map:!source_map ~target_map:!target_map !pairs in
        let relation=defer(fun()->any(Array.to_list(Array.map(fun event->
          check();
          match event.update with
          | Simple update->
            remap movement.enter_source update.condition &&& remap movement.enter_target update.assigned
          | Mixed _ | Local_relation _->assert false)peers))) in
        let read_support=Array.to_list peers |> List.concat_map(fun e->e.read_support)
          |> List.sort_uniq Int.compare in
        let level=Array.fold_left(fun n e->max n e.level)representative.level peers in
        let provenance=Array.to_list peers |> List.concat_map(fun peer->peer.provenance) in
        {representative with update=Local_relation movement;assignment_key=None;same_write_union=true;provenance;
          guard=t;overflow=f;relation;read_support;level}
      end in
    let events=Array.to_list(Array.mapi(fun i event->
      match event.update with
      | Simple update->
        let written=update.overwritten in
        (match Hashtbl.find_opt first written with
         | None->[event]
         | Some index when index=i->
           let peers=Hashtbl.find groups written |> List.rev |> Array.of_list in
           chunks 32 peers |> Array.map(union written) |> Array.to_list
         | Some _->[])
      | Mixed _ | Local_relation _->[event])events) |> List.concat |> Array.of_list in
    events,!unions

  let configure_events ?(check=(fun()->())) ~union_width ~stable_indices model =
    let unique=List.sort_uniq Int.compare in
    let events=Array.mapi(fun ti e->
      if e.read_support<>[] || e.write_set<>[] then e else begin
        let tr=model.net.transitions.(ti) in
        let read_support=List.concat_map(fun i->Array.to_list model.fields.(i).current)(Petri.Arcs.touched tr) |> unique in
        let write_set=List.concat_map(fun i->Array.to_list model.fields.(i).current)e.affected |> unique in
        {e with read_support;write_set}
      end)model.events |> Array.map(fun e->{e with level=List.fold_left max 0(e.read_support@e.write_set)}) in
    let support e=unique(e.read_support@e.write_set) in
    let compare_support a b=let c=Int.compare(List.length(support a))(List.length(support b)) in if c=0 then String.compare a.id b.id else c in
    (match model.config.event_order with
      | "reverse"->let copy=Array.copy events in Array.iteri(fun i _->events.(i)<-copy.(Array.length events-i-1))events
      | "top"->Array.stable_sort(fun a b->Int.compare a.level b.level)events
      | "support"->Array.stable_sort compare_support events
      | _->());
    let explore_events=match model.reduction with
      | None->events
      | Some reduction->
        let index=Hashtbl.create(Array.length model.net.transitions) in
        Array.iteri(fun i (tr:Petri.transition)->Hashtbl.add index tr.id i)model.net.transitions;
        Array.of_list(Array.to_list events |> List.filter(fun e->
          let i=Hashtbl.find index e.id in
          (Reduction.transition_representative reduction).(i)=i && not (Reduction.disabled_transitions reduction).(i))) in
    let within_components=model.config.event_groups="component" in
    let assignments=fuse_assignments ~check ~within_components explore_events in
    let preimage_events,effect_fusion_stats=if model.config.effect_fusion && Config.local_relation model.config then
      fuse_preimage_effects ~check model.net assignments
    else assignments,{before=Array.length assignments;after=Array.length assignments;families=0;fused_transitions=0} in
    let image_events,unions=if union_width=0 then assignments,0 else
      union_same_write ~check ~first_scratch:(model.required_variables-union_width)
        ~width:union_width assignments in
    model.metrics.same_write_unions<-unions;
    model.metrics.same_write_merged<-Array.length assignments-Array.length image_events;
    let event_groups=if model.config.event_groups="size" then chunks model.config.group image_events
      else if model.config.event_groups="overlap" then
        overlap_groups ~check ~variables:model.required_variables ~limit:model.config.group image_events
      else begin
      let labels=if within_components then
        Event_components.labels ~check ~vertices:model.required_variables (Array.map support image_events)
        else [||] in
      let units=if model.config.event_groups="nupn" then Some(Nupn.groups model.net) else None in
      let buckets=Hashtbl.create 16 and keys=ref [] in
      let active_rank=if not stable_indices then None else begin
        let ranks=Array.make model.required_variables 0 in
        List.iteri(fun rank variable->ranks.(variable)<-rank)model.vars;
        Some ranks
      end in
      Array.iteri(fun i e->
        let bits=support e in
        let key=match units with
          | Some units->List.mapi(fun k places->k,Array.exists(fun i->List.exists(fun v->List.mem v bits)(Array.to_list model.fields.(i).current))places)units |> List.filter_map(fun(k,touches)->if touches then Some(string_of_int k) else None) |> String.concat ","
          | None when within_components->string_of_int labels.(i)
          | None->
            let level=Option.fold ~none:e.level ~some:(fun ranks->ranks.(e.level))active_rank in
            string_of_int(level / model.config.group) in
        if not(Hashtbl.mem buckets key) then keys:=key::!keys;
        Hashtbl.replace buckets key (e::Option.value ~default:[](Hashtbl.find_opt buckets key)))image_events;
      List.rev !keys |> List.concat_map(fun key->chunks model.config.group(Array.of_list(List.rev(Hashtbl.find buckets key))) |> Array.to_list) |> Array.of_list
    end in
    (* The generic partitioned mode keeps one union relation for exploration;
       original events and guards remain available to property evaluation. *)
    let dependency=Dependency.make ~net:model.net ~place_support:model.place_support
      ~place_variables:(Array.map(fun field->Array.to_list field.current)model.fields) () in
    let planning_model={model with dependency=Some dependency;events} in
    let relation_partitions=if (Config.groups_relation model.config && not(Config.compact_same_write model.config))
      || model.config.relation="partitioned" then
      Some(build_relation_partitions ~check planning_model explore_events) else None in
    {model with events;explore_events;image_events;preimage_events;effect_fusion_stats;event_groups;relation_partitions;dependency=Some dependency}
  let compile_prepared ?(check=(fun()->())) ?(progress=(fun _->())) ?profile_events ?(constraints=[]) ?(probe_and=fun a b->Some(a &&& b))
      ?automatic ?and_exists_assign ?and_exists_assign_except ?(defer_event_relations=false) ~backend plan net config =
    let automatic=Option.value ~default:config.Config.auto_strat automatic in
    let planned_variables=match plan with
      | Legacy layout->layout.legacy_required
      | Reduced(_,layout,_)->layout.required in
    Config.check_symbolic_variables planned_variables;
    let filter_frontier=config.Config.strategy="bfs-frontier" && Config.local_relation config
        && (config.exam="ReachabilityDeadlock" ||
            (backend=Config.Table && config.exam="StateSpace" && Array.length net.Petri.transitions>=128) ||
            Petri.is_unit_marked_graph ~check net) in
    let defer_relations=config.relation="partitioned" ||
      ((filter_frontier || (defer_event_relations && Config.local_relation config))
       && Option.is_none profile_events) in
    let model=match plan with
      | Legacy layout->compile_legacy ~backend layout net config
      | Reduced(reduction,layout,timings)->compile_reduced ~check ~progress ?profile_events
          (* Partitioned exploration builds only the representatives needed by
             certified transition-family factors, plus residual events. *)
          ~automatic ~constraints ~probe_and ~backend ~defer_relations
          reduction layout timings net config in
    progress "grouping";
    let start=Unix.gettimeofday() in
    let union_width,stable_indices=match plan with Legacy _->0,false
      | Reduced(_,layout,_)->layout.union_width,Option.is_some layout.reservation in
    let configured=configure_events ~check ~union_width ~stable_indices model in
    {configured with filter_frontier;and_exists_assign;and_exists_assign_except;
      preparation_timings=model.preparation_timings @ ["grouping",Unix.gettimeofday()-.start]}
  (* Internal edges of a certified phase preserve its fixed bit values.
     Local relations are cofactors of both their source and target frames;
     neither the relation nor the quantification and renaming maps need
     coordinates for these constants during a firing. *)
  let specialize_phase ~check ~fixed ~known
      ?(restrict_constants=fun bindings->
        let mask=VarsSet.from_list(List.map fst bindings) in
        let cube=all(List.map(fun(v,value)->assertvar v value)bindings) in
        fun root->and_exists mask root cube)
      ~restrict ~keep ~seed model =
    let variables=VarsSet.from_list(List.map fst fixed) in
    let cube=lazy(all(List.map(fun(v,value)->assertvar v value)fixed)) in
    let active v=not(VarsSet.mem v variables) in
    let local=Config.local_relation model.config in
    let moved map v=Option.value ~default:v (VarsMap.find_opt v map) in
    let active_frame leave v=active (moved leave v) in
    let specialize_movement movement =
      {source=VarsSet.filter (active_frame movement.leave_source) movement.source;
       target=VarsSet.filter (active_frame movement.leave_target) movement.target;
       enter_source=VarsMap.filter(fun v _->active v)movement.enter_source;
       leave_source=VarsMap.filter(fun _ v->active v)movement.leave_source;
       enter_target=VarsMap.filter(fun v _->active v)movement.enter_target;
       leave_target=VarsMap.filter(fun _ v->active v)movement.leave_target} in
    let specialize_relation movement relation =
      if fixed=[] then relation else defer(fun()->
        check();
        (* The two frames can share axes of unchanged fields. Require the
           same constant on a shared axis, even for an inconsistent input. *)
        let exception Conflicting_axes in
        let add bindings v value=match VarsMap.find_opt v bindings with
          | Some previous when previous<>value->raise Conflicting_axes
          | _->VarsMap.add v value bindings in
        try
          let bindings=List.fold_left(fun bindings (v,value)->
            let bindings=add bindings (moved movement.enter_source v) value in
            add bindings (moved movement.enter_target v) value)VarsMap.empty fixed in
          restrict_constants (VarsMap.bindings bindings) (Deferred.force relation)
        with Conflicting_axes->f) in
    let originals=Hashtbl.create 32 in
    let transitions=Hashtbl.create(Array.length model.net.transitions) in
    Array.iter(fun(tr:Petri.transition)->Hashtbl.add transitions tr.id tr)model.net.transitions;
    let events=Array.to_list model.explore_events |> List.filter_map(fun event->
      check();
      if not(keep event.id) then None else begin
        let tr=Hashtbl.find transitions event.id in
        let pre=List.filter(fun(p,_)->Option.is_none known.(p))tr.Petri.pre in
        let guard=if List.exists(fun(p,w)->Option.fold ~none:false ~some:(fun value->Z.lt value w)known.(p))tr.pre then f
          else all(List.map(fun(p,w)->not'(bits_le (Array.map restrict (token_bits model p)) (Z.pred w)))pre) in
        if equals guard f || equals event.guard f then None else
        let overflow=restrict event.overflow in
        let update,relation=match event.update with
          | Simple update->Simple {condition=guard &&& not' overflow;
              overwritten=List.filter active update.overwritten;assigned=restrict update.assigned},event.relation
          | Local_relation movement when local->
            Local_relation(specialize_movement movement),specialize_relation movement event.relation
          | Mixed update when local->
            let movement=update.movement in
            let project_source=VarsSet.filter (active_frame movement.leave_source) update.project_source in
            let project_target=VarsSet.diff update.project_target variables in
            let fixed_values=restrict update.fixed_values in
            Mixed{movement=specialize_movement movement;project_source;project_target;fixed_values},
              specialize_relation movement event.relation
          | other->other,event.relation in
        let write_set=List.filter active event.write_set in
        let read_support=List.concat_map(fun(p,_)->model.place_support.(p))pre @ write_set
          |>List.filter active |>List.sort_uniq Int.compare in
        let assignment_key=match update with Simple _->event.assignment_key|_->None in
        let specialized={event with guard;overflow;update;relation;assignment_key;read_support;write_set;
          level=List.fold_left max 0 (read_support@write_set)} in
        Hashtbl.add originals event.id (if local then specialized else event);
        Some specialized
      end) |> Array.of_list in
    let images=fuse_assignments ~check ~within_components:false events in
    (* Independence is established in the original marking coordinates.
       A place with no input arc in this phase is only an additive output.
       Independent firings that both add tokens to it still commute, and
       its exact accumulated value remains in the symbolic state. *)
    let passive=Array.make(Array.length model.net.places)true in
    Array.iter(fun event->
      let tr=Hashtbl.find transitions event.id in
      List.iter(fun(p,_)->passive.(p)<-false)tr.Petri.pre)events;
    let support event=
      List.concat_map(fun id->
        let tr=Hashtbl.find transitions id in
        Petri.Arcs.touched tr)event.provenance
      |> List.filter(fun p->Option.is_none known.(p) && not passive.(p))
      |> List.sort_uniq Int.compare in
    let labels=Event_components.labels ~check ~vertices:(Array.length model.net.places)
      (Array.map support images) in
    let components=Hashtbl.create 32 in
    Array.iteri(fun i event->let label=labels.(i) in
      Hashtbl.replace components label (event::Option.value ~default:[](Hashtbl.find_opt components label)))images;
    let groups=Hashtbl.to_seq components |>List.of_seq |>List.sort(fun(a,_)(b,_)->Int.compare a b)
      |>List.map(fun(_,events)->
        let events=Array.of_list events in
        Array.stable_sort(fun a b->Int.compare a.level b.level)events;
        chunks model.config.group events) in
    let offset=ref 0 in
    let ranges=List.map(fun groups->let first= !offset in offset:=first+Array.length groups;first,!offset)groups in
    let phase_image event states=
      let enabled=states &&& event.guard in
      let original=Hashtbl.find originals event.id in
      if local then begin
        (* Keep the pre-projection overflow predicate: an affine projection
           of the phase may have removed additional write-only axes. *)
        let filtered=enabled &&& not' original.overflow in
        match original.update with
        | Local_relation movement->post_relation movement original.relation filtered
        | Mixed update->post_mixed update original.relation filtered
        | Simple _->assert false
      end else restrict(image ~guarded:true model original (enabled &&& Lazy.force cube)) in
    let tokens=Some(Array.init(Array.length model.net.places)(fun place->
      defer(fun()->Array.map restrict (token_bits model place)))) in
    {model with phase_components=Some ranges;phase_image=Some phase_image;tokens;vars=List.filter active model.vars;
      config={model.config with strategy="block-delta"};metrics=metrics();
      initial=restrict seed;domain=defer(fun()->restrict(domain model));
      events;explore_events=events;image_events=images;preimage_events=images;
      event_groups=Array.concat groups;relation_partitions=None}

  (* A certified affine reconstruction makes the selected write-only
     coordinates redundant during the local closure. Relational images
     may use any encoded old value: their other outputs are independent
     of those coordinates, and the real firing is always representable. *)
  let project_phase ~drop model =
    let variables=VarsSet.from_list drop in
    let project root=remove_variables variables root in
    let active v=not(VarsSet.mem v variables) in
    let specialize event=
      let update=match event.update with
        | Simple update->Simple{condition=project update.condition;
          overwritten=List.filter active update.overwritten;assigned=project update.assigned}
        | other->other in
      let read_support=List.filter active event.read_support and write_set=List.filter active event.write_set in
      {event with update;guard=project event.guard;overflow=project event.overflow;
       read_support;write_set;level=List.fold_left max 0(read_support@write_set)} in
    let original=Option.get model.phase_image in
    {model with phase_image=Some(fun event states->project(original event states));
      vars=List.filter active model.vars;initial=project model.initial;
      domain=defer(fun()->project(domain model));metrics=metrics();
      events=Array.map specialize model.events;
      explore_events=Array.map specialize model.explore_events;
      image_events=Array.map specialize model.image_events;
      preimage_events=Array.map specialize model.preimage_events;
      event_groups=Array.map(Array.map specialize)model.event_groups}

  let compile ?check ?(progress=(fun _->())) ?profile_events ?floor_bounds net config =
    let plan=prepare ?check ~progress ?floor_bounds net config in
    compile_prepared ?check ~progress ?profile_events ~backend:Config.C68mt plan net config
  let assignment_fusion_json model =
    let before=Array.length model.explore_events and after=Array.length model.image_events in
    let partitions=Option.fold ~none:0 ~some:List.length model.relation_partitions in
    let plans=Option.fold ~none:[] ~some:(fun plans->List.map(fun plan->
      let factors=Array.mapi(fun i (_,support)->{Symbolic_plan.label="factor-"^string_of_int i;
        support=VarsSet.elements support})plan.factors in
      `Assoc["cache_key",`String plan.cache_key;
        "relation",Symbolic_plan.relation_to_json plan.expression;
        "states",Symbolic_plan.states_to_json plan.state_plan;
        "schedule",Symbolic_plan.support_stats plan.schedule factors])plans)model.relation_partitions in
    `Assoc["events_before",`Int before;"events_after",`Int after;"merged_events",`Int(before-after);
      "same_write_unions",`Int model.metrics.same_write_unions;
      "same_write_merged_events",`Int model.metrics.same_write_merged;
      "relation_partitions",`Int partitions;"factored_families",`Int model.metrics.factored_families;
      "factored_transitions",`Int model.metrics.factored_transitions;"factored_factors",`Int model.metrics.factored_factors;
      "planning_seconds",`Float model.metrics.planning_seconds;
      "planning_budget_seconds",`Float model.metrics.planning_budget_seconds;
      "planning_budget_exhausted",`Bool model.metrics.planning_budget_exhausted;
      "dependency_version",(match model.dependency with None->`Null | Some dependency->`String(Dependency.version dependency));
      "plans",`List plans;
      "transformations",`List(List.rev_map Transform_contract.to_json model.metrics.transform_certificates);
      "preimage_effect_fusion",`Assoc["enabled",`Bool model.config.effect_fusion;
        "events_before",`Int model.effect_fusion_stats.before;"events_after",`Int model.effect_fusion_stats.after;
        "families",`Int model.effect_fusion_stats.families;"transitions",`Int model.effect_fusion_stats.fused_transitions]]

  let shortcut_node_limit=100_000
  let shortcut_work_limit=100_000
  let block_power_work_limit=500_000

  let default_shortcut_budget run =
    try run() with Out_of_memory->Gc.full_major();None

  let relation_powers ~check ~and_exists_bounded ~shortcut_budget ~variable_limit
      ~power_count ~union model sequence =
    let work_limit=if union then block_power_work_limit else shortcut_work_limit in
    let limited set left right =
      check();
      and_exists_bounded ~work:work_limit set left right in
    let keep_small = function
      | Some diagram when count_nodes diagram<=shortcut_node_limit -> Some diagram
      | _ -> None in
    (* Only the written variables need three coordinates for composition.
       Read-only variables keep a single coordinate in every frame. *)
    let writes=VarsSet.from_list (List.concat_map (fun event -> event.write_set) sequence) in
    let variables=List.length model.vars + 2 * VarsSet.cardinal writes in
    if variables>variable_limit || VarsSet.is_empty writes then None else begin
      let offset=ref 0 in
      let slots=List.map (fun v ->
        let x= !offset in
        if VarsSet.mem v writes then begin
          offset:=x+3;
          v,(x,x+1,x+2)
        end else begin
          offset:=x+1;
          v,(x,x,x)
        end) model.vars in
      let map mapping=VarsMap.from_list (List.map mapping slots) in
      let changed=List.filter (fun (_,(x,y,_)) -> x<>y) slots in
      let changed_map mapping=VarsMap.from_list (List.map mapping changed) in
      let old_to_first=map (fun (v,(x,_,_)) -> v,x) in
      let old_to_second=map (fun (v,(_,y,_)) -> v,y) in
      let to_later=VarsMap.from_list (List.concat_map (fun (_,(x,y,z)) -> [x,y;y,z]) changed) in
      let third_to_second=changed_map (fun (_,(_,y,z)) -> z,y) in
      let second_to_old=map (fun (v,(_,y,_)) -> y,v) in
      let variable_set select=VarsSet.from_list (List.map (fun (_,slot) -> select slot) changed) in
      let first=variable_set (fun (x,_,_) -> x) in
      let middle=variable_set (fun (_,y,_) -> y) in
      let compose a b = shortcut_budget(fun()->
        limited middle a (rename_variables to_later b)
        |> Option.map (rename_variables third_to_second) |> keep_small) in
      let image states relation = shortcut_budget(fun()->
        limited first (rename_variables old_to_first states) relation
        |> Option.map (rename_variables second_to_old) |> keep_small) in
      let relation_of_event event = shortcut_budget(fun()->
        let written=VarsSet.from_list event.write_set in
        let identity=all (List.filter_map (fun (v,(x,y,_)) ->
          if VarsSet.mem v written then None else Some (equal_var x y)) changed) in
        let relational_update movement =
          let moved mapping v=Option.value ~default:v (VarsMap.find_opt v mapping) in
          let pairs=List.concat_map (fun (v,(x,y,_)) ->
            let source=moved movement.enter_source v in
            if VarsSet.mem source movement.source then [source,x;moved movement.enter_target v,y]
            else [source,x]) slots in
          let update=rename_variables (VarsMap.from_list pairs) (Deferred.force event.relation) in
          if not(Config.local_relation model.config) then Some update else
          let guard=rename_variables old_to_first event.guard in
          let no_overflow=rename_variables old_to_first (not' event.overflow) in
          Option.bind (limited VarsSet.empty guard no_overflow)
            (fun condition -> limited VarsSet.empty condition update) in
        let update=match event.update with
          | Simple update ->
            limited VarsSet.empty (rename_variables old_to_first update.condition)
              (rename_variables old_to_second update.assigned)
          | Local_relation movement ->relational_update movement
          | Mixed update->
            Option.bind (relational_update update.movement) (fun relation->
              limited VarsSet.empty relation (rename_variables old_to_second update.fixed_values)) in
        Option.bind update (fun relation -> limited VarsSet.empty relation identity)
        |> keep_small) in
      let combine a b=
        if union then shortcut_budget(fun()->
          limited VarsSet.empty (not' a) (not' b) |> Option.map not' |> keep_small)
        else compose a b in
      let relation=match sequence with
        | [] -> None
        | first::rest ->
          List.fold_left (fun left event ->
            Option.bind left (fun left ->
              Option.bind (relation_of_event event) (combine left)))
            (relation_of_event first) rest in
      let rec powers acc left depth =
        if depth>=power_count then acc else
        match compose left left with
        | Some next when not (equals next f || equals next left) ->
          powers (next::acc) next (depth+1)
        | _ -> acc in
      match relation with
      | Some relation when not (equals relation f) ->
        let jumps=powers [relation] relation 1 in
        if List.length jumps<2 then None else Some(image,jumps,variables)
      | _ -> None
    end

  let make_loop_shortcuts ~check ~and_exists_bounded
      ?(shortcut_budget=default_shortcut_budget) ?(variable_limit=Config.variable_capacity Config.C68mt) model =
    match model.reduction with
    | None -> []
    | Some reduction ->
      let events=Hashtbl.create (Array.length model.events) in
      Array.iter (fun event -> Hashtbl.add events event.id event) model.events;
      Loop_candidates.find ~check model.net reduction
      |> List.filter_map(fun (candidate:Loop_candidates.t)->
        let sequence=List.map(fun i->Hashtbl.find events model.net.transitions.(i).id)
          candidate.transitions in
        try
          match relation_powers ~check ~and_exists_bounded ~shortcut_budget ~variable_limit
              ~power_count:candidate.power_count ~union:false model sequence with
          | None->None
          | Some(image,jumps,variables)->
            let transitions=List.map(fun event->event.id)sequence in
            let shortcut={transitions;max_repetitions=1 lsl (List.length jumps-1);variables} in
            model.metrics.loop_shortcuts<-shortcut::model.metrics.loop_shortcuts;
            Some(image,jumps,ref false)
        with Out_of_memory->None)

  let metrics_json model =
    let m=model.metrics in
    let simple=Array.fold_left(fun n e->match e.update with Simple _->n+1 | _->n)0 model.explore_events in
    `Assoc(["symbolic_images",`Int m.images;"symbolic_skipped_images",`Int m.skipped_images;
      "symbolic_preimages",`Int m.preimages;"rounds",`Int m.rounds;
      "overflow_predicates",`Int m.overflow_predicates;
      "overflow_static_pruned",`Int m.overflow_static_pruned;
      "pending_peak_batches",`Int m.queue_peak;"batch_merges",`Int m.merges;
      "intermediate_peak_decision_nodes",(if model.config.diagnostics then `Int m.peak_nodes else `Null);
      "intermediate_node_seconds",`Float m.node_seconds;
      "simple_events",`Int simple;"relational_events",`Int(Array.length model.explore_events-simple);
      "event_groups",`Int(Array.length model.event_groups);
      "loop_shortcut_images",`Int m.shortcut_images;
      "loop_shortcut_variables",(match m.loop_shortcuts with
          | [] -> `Null
          | shortcuts -> `Int (List.fold_left (fun largest s -> max largest s.variables) 0 shortcuts));
      "loop_shortcuts",`List(List.rev_map (fun shortcut ->
          `Assoc["transitions",`List(List.map (fun id -> `String id) shortcut.transitions);
                 "max_repetitions",`Int shortcut.max_repetitions;
                 "variables",`Int shortcut.variables]) m.loop_shortcuts);
     "assignment_fusion",assignment_fusion_json model;
      "relation_groups",(match model.relation_partitions with None->`Null | Some groups->`Int(List.length groups))]
      @ block_power_metrics model)
  let block_transition_ids model =
    Array.map(fun events->Array.to_list events |> List.concat_map(fun event->event.provenance))model.event_groups

  let explore ?(check=(fun()->())) ?(on_round=fun _ -> ()) ?(on_states=fun _ -> ())
      ?on_frontier ?on_bound_exceeded ?profile ?and_exists_bounded
      ?resume ?(resume_verified=false) ?resume_closed ?on_reached ?on_verified ?on_block_closed ?intersects ?close_below
      ?saturation_budget
      ?(shortcut_budget=default_shortcut_budget) ?(shortcut_variable_limit=Config.variable_capacity Config.C68mt) model =
    let saturation_budget=Option.value ~default:shortcut_budget saturation_budget in
    let visit states=on_states states;observe model states in
    let measure_overflow f=measure_bfs profile (fun p->p.overflow_checks) f in
    (* Every strategy presents monotonically accumulated states or disjoint
       frontier batches here. Checking an already checked marking against all
       overflow guards at every block-closure sub-round is redundant. *)
    let checked_overflow_states=ref f and incremental_overflow=ref true in
    let overflow_report=Option.map(fun callback witness->
      callback witness;
      (* A caller that accepts an overflow may have changed the usable bounds. *)
      incremental_overflow:=false)on_bound_exceeded in
    let tick states=check();
      let candidates=if !incremental_overflow then states &&& not' !checked_overflow_states else states in
      if not(equals f candidates) then begin
        measure_overflow (fun()->check_overflow ~check ?profile ?intersects ?on_bound_exceeded:overflow_report model candidates);
        if !incremental_overflow then
          checked_overflow_states:= !checked_overflow_states ||| candidates
      end;
      visit states in
    let round ()=model.metrics.rounds<-model.metrics.rounds+1;on_round model.metrics.rounds in
    let filter states known=measure_bfs profile (fun p->p.frontier_filter)
      (fun()->states &&& not' known) in
    let apply ?exclude event states=
      let project=match exclude,event.update,model.and_exists_assign_except with
        | Some known,Simple update,Some project->Some(fun()->
          model.metrics.images<-model.metrics.images+1;
          project (VarsSet.from_list update.overwritten) states update.condition update.assigned known)
        | _->None in
      let image ()=match project with Some compute->compute ()|None->image model event states in
      let compute ()=measure_bfs profile (fun p->p.local_images) (fun()->
        if event.same_write_union then measure_bfs profile (fun p->p.same_write_images)
          (fun()->image ())
        else image ()) in
      let result=match profile with
        | None->compute ()
        | Some p->
          let previous=p.active_image in
          p.active_image<-Some event.id;
          Fun.protect ~finally:(fun()->p.active_image<-previous) compute in
      observe model result;
      match project,exclude with None,Some known->filter result known|_->result in
    let close_group states events =
      let rec loop old=round();tick old;
        let next=old ||| grouped model.config.group (fun e->apply e old)(Array.to_list events) in
        if equals old next then old else loop next in loop states in
    match model.config.strategy with
    | "block-delta" ->
      let reached=ref(Option.fold ~none:model.initial ~some:(fun seed->model.initial ||| seed)resume) in
      (* Every successor from a watermark is already in the committed
         reachable set. The watermark itself need not be closed. *)
      let closed=Array.make (Array.length model.event_groups) f in
      let epoch=ref 0 and resume_index=ref 0 in
      let local=Config.local_relation model.config && Option.is_some model.reduction in
      let can_resume=resume_verified && Option.is_some resume && local in
      let transition_ids=Option.map(fun _->block_transition_ids model)on_block_closed in
      let report_closed index stamp states=
        Option.iter(fun report->report index (Option.get transition_ids).(index) stamp states)on_block_closed in
      Option.iter(fun watermarks->
        if can_resume && Array.length watermarks=Array.length closed then
          Array.iteri(fun index ->function
            | None->()
            | Some(stamp,states)->
              closed.(index)<-states;
              if stamp> !epoch then begin epoch:=stamp;resume_index:=index end;
              if not(equals states f) then report_closed index stamp states)watermarks)resume_closed;
      let mark_closed index states =
        if not(equals closed.(index) states) then begin
          closed.(index)<-states;
          if local && !incremental_overflow && Option.is_some on_block_closed then begin
            incr epoch;
            report_closed index !epoch states
          end
        end in
      let check_successor=if local then
        overflow_after_image ~check ?profile ?intersects ?on_bound_exceeded:overflow_report model
        else fun ?shortcut:_ _ _->() in
      let check_states states=measure_overflow(fun()->
        check_overflow ~check ?profile ?intersects ?on_bound_exceeded:overflow_report model states) in
      let planning_seconds=ref 0. in
      let planning_limit=min 60. (model.config.timeout*.0.05) in
      let suffix_failures=Array.make (Array.length model.event_groups) 0 in
      let suffix_failed_seconds=ref 0. in
      let suffix_failure_limit=min 120. (model.config.timeout*.0.05) in
      let highest=List.fold_left max 0 model.vars in
      let checkpoint states=Option.iter(fun save->save states)on_reached in
      let verified states=if local && !incremental_overflow then
        Option.iter(fun save->save states)on_verified in
      let commit states=reached:=states;checkpoint states;verified states in
      checkpoint !reached;
      (* The caller may retain a fully checked set across a compatible bound
         increase. Its committed states include the initial marking. *)
      if not can_resume then check_states !reached;
      verified !reached;
      let close index events =
        check();
        let productive=ref 0 and considered=ref false and powers=ref None in
        let sequence=Array.to_list events in
        let level=Array.fold_left(fun high event->max high event.level) 0 events in
        let suffix_eligible=local && highest-max 5 level>=8 in
        let tried_suffix=ref false in
        let writer=lazy(
          let event=List.hd sequence in
          let write_set=List.concat_map(fun e->e.write_set)sequence |> List.sort_uniq Int.compare in
          {event with write_set}) in
        let finish_extra next extra =
          try
            if !incremental_overflow then
              measure_overflow(fun()->check_successor ~shortcut:true (Lazy.force writer) extra)
            else check_states extra
          with Bound.Overflow _ as error->checkpoint next;raise error in
        let saturate delta =
          match close_below with
          | Some close_below when suffix_eligible && !productive>0 && not !tried_suffix &&
                                  suffix_failures.(index)<2 && !suffix_failed_seconds<suffix_failure_limit->
            tried_suffix:=true;
            model.metrics.suffix_probes<-model.metrics.suffix_probes+1;
            let close ~check:check_slice root =
              let rec loop reached pending =
                check_slice();check();
                let successors=grouped model.config.group (fun event->
                  check_slice();image model event pending) sequence in
                let fresh=successors &&& not' reached in
                if equals fresh f then reached else loop (reached ||| fresh) fresh in
              loop root root in
            let started=Unix.gettimeofday() in
            let result=measure_bfs profile (fun p->p.suffix_saturation) (fun()->
              saturation_budget(fun()->
                match close_below ~level ~close delta with
                | None->None
                | Some(closed,calls,hits)->
                  model.metrics.suffix_closures<-model.metrics.suffix_closures+calls;
                  model.metrics.suffix_cache_hits<-model.metrics.suffix_cache_hits+hits;
                  let extra=closed &&& not' !reached in
                  let next= !reached ||| extra in
                  finish_extra next extra;
                  Some next)) in
            (match result with
             | None->
               suffix_failed_seconds:= !suffix_failed_seconds+.(Unix.gettimeofday()-.started);
               suffix_failures.(index)<-suffix_failures.(index)+1;None
             | Some next->
               model.metrics.suffix_successes<-model.metrics.suffix_successes+1;
               suffix_failures.(index)<-0;Some next)
          | _->None in
        let boost fresh known =
          match and_exists_bounded with
          | Some bounded when local && not(equals fresh f)->
            if not !considered && !productive>=2 && !planning_seconds<planning_limit then begin
              considered:=true;
              model.metrics.block_power_probes<-model.metrics.block_power_probes+1;
              let started=Unix.gettimeofday() in
              let plan=relation_powers ~check ~and_exists_bounded:bounded ~shortcut_budget
                ~variable_limit:shortcut_variable_limit ~power_count:5 ~union:true model sequence in
              planning_seconds:= !planning_seconds+.(Unix.gettimeofday()-.started);
              Option.iter(fun (image,jumps,_)->
                model.metrics.block_power_plans<-model.metrics.block_power_plans+1;
                let count=List.length jumps-1 in
                model.metrics.block_power_max<-max model.metrics.block_power_max (1 lsl count);
                powers:=Some(image,List.take count jumps))plan
            end;
            let bounded_and a b=bounded ~work:block_power_work_limit VarsSet.empty a b in
            let merge a b=shortcut_budget(fun()->bounded_and (not' a) (not' b) |> Option.map not') in
            let rec try_powers image = function
              | [] -> powers:=None;fresh,known
              | power::rest as remaining->
                model.metrics.block_power_images<-model.metrics.block_power_images+1;
                let extra=Option.bind (image fresh power) (fun endpoint->
                  shortcut_budget(fun()->bounded_and endpoint (not' known))) in
                let result=Option.bind extra (fun extra->
                  if equals extra f then None else
                  Option.bind (merge fresh extra) (fun delta->
                    Option.bind (merge known extra) (fun reached->
                      let safe=shortcut_budget(fun()->
                        finish_extra reached extra;
                        Some extra) in
                      Option.map(fun _->delta,reached)safe))) in
                (match result with
                 | None->try_powers image rest
                 | Some result->
                   powers:=Some(image,remaining);
                   model.metrics.block_power_hits<-model.metrics.block_power_hits+1;
                   result) in
            (match !powers with None->fresh,known | Some(image,jumps)->try_powers image jumps)
          | _->fresh,known in
        let rec advance delta =
          if not(equals delta f) then begin
            if not local || not !incremental_overflow then check_states delta;
            match saturate delta with
            | Some next->round();commit next;mark_closed index next;visit next
            | None->
              round();visit !reached;
              let old= !reached in
              let fresh=grouped model.config.group (fun event->
                check();
                let successor=apply ~exclude:old event delta in
                if local && !incremental_overflow then begin
                  try measure_overflow(fun()->check_successor event successor)
                  with Bound.Overflow _ as error->
                    Option.iter(fun save->
                      save old;
                      Option.iter(fun bounded->
                        Option.iter save (shortcut_budget(fun()->
                          bounded ~work:block_power_work_limit VarsSet.empty (not' old) (not' successor)
                          |> Option.map not')))and_exists_bounded)on_reached;
                    raise error
                end;
                successor)sequence in
              if not(equals fresh f) then incr productive;
              let known=measure_bfs profile (fun p->p.unions) (fun()->old ||| fresh) in
              (* Every endpoint is reachable by real firings. Keep processing
                 ordinary images of all new states, including the endpoints. *)
              let delta,next=measure_bfs profile (fun p->p.block_powers) (fun()->boost fresh known) in
              commit next;
              mark_closed index old;
              advance delta
          end in
        if not(equals !reached closed.(index)) then begin
          advance (filter !reached closed.(index));
          mark_closed index !reached
        end in
      let rec sweep start =
        let old= !reached in
        let count=Array.length model.event_groups in
        (* Continue near the most recently processed block before revisiting
           earlier blocks. Every sweep still covers every block. *)
        for offset=0 to count-1 do
          let index=(start+offset) mod count in
          close index model.event_groups.(index)
        done;
        if equals old !reached then old else sweep 0 in
      visit !reached;
      (match model.phase_components with
       | None->sweep !resume_index
       | Some components->
         (* Certified independent phase components commute, including
            shared outputs that only accumulate tokens. Finish one
            component and release its watermarks. The common state root
            preserves correlations in the incoming set. *)
         List.iter(fun(first,past)->
           let rec close_component ()=
             let old= !reached in
             for index=first to past-1 do close index model.event_groups.(index) done;
             if not(equals old !reached) then close_component () in
           close_component ();
           for index=first to past-1 do closed.(index)<-f done)components;
         !reached)
    | "hierarchical-closure"->
      let levels=Array.to_list model.image_events |> List.map(fun e->e.level) |> List.sort_uniq Int.compare |> Array.of_list in
      let buckets=Array.map(fun level->Array.to_list model.image_events |> List.filter(fun e->e.level=level))levels in
      let rec close k states=round();tick states;
        if k<0 then states else
        let lower=close(k-1)states in
        let next=lower ||| grouped model.config.group(fun e->apply e lower)buckets.(k) in
        if equals lower next then lower else close k next in
      close(Array.length levels-1)model.initial
    | "block-closure" when Config.local_relation model.config && Option.is_some model.reduction->
      (* Every source has already passed the overflow check. An image only
         needs to retest predicates reading its writes, on newly seen states. *)
      let check_successor=overflow_after_image ~check ?profile ?intersects ?on_bound_exceeded:overflow_report model in
      let close_block states events =
        let rec loop old =
          round();
          if !incremental_overflow then begin check();visit old end else tick old;
          let next=old ||| grouped model.config.group (fun event->
            let successor=apply event old in
            if !incremental_overflow then measure_overflow(fun()->
              check_successor event (successor &&& not' old));
            successor)(Array.to_list events) in
          if equals old next then old else loop next in
        loop states in
      let rec loop old =
        round();
        if !incremental_overflow then begin check();visit old end else tick old;
        let next=Array.fold_left close_block old model.event_groups in
        if equals old next then old else loop next in
      measure_overflow(fun()->check_overflow ~check ?profile ?intersects ?on_bound_exceeded:overflow_report model model.initial);
      loop model.initial
    | "block-closure"->
      let rec loop old=round();tick old;
        let next=Array.fold_left close_group old model.event_groups in
        if equals old next then old else loop next in loop model.initial
    | "chaining" when Config.local_relation model.config->
      (* Every state in reached has been checked. An image can only change a
         predicate that reads a bit written by its event. *)
      let incremental=ref true in
      let report=Option.map(fun callback witness->
          callback witness;
          (* A caller that accepts an overflow can no longer use this invariant. *)
          incremental:=false)on_bound_exceeded in
      let check_successor=overflow_after_image ~check ?profile ?intersects ?on_bound_exceeded:report model in
      let before states =
        check();
        if not !incremental then measure_overflow (fun()->check_overflow ~check ?profile ?intersects ?on_bound_exceeded model states);
        visit states in
      let rec loop old=
        let next=Array.fold_left(fun reached event->
            before reached;
            let successor=apply event reached in
            if !incremental then measure_overflow (fun()->check_successor event successor);
            measure_bfs profile (fun p->p.unions) (fun()->reached ||| successor))old model.image_events in
        if equals old next then old else begin round();before next;loop next end in
      round();
      check();
      measure_overflow (fun()->check_overflow ~check ?profile ?intersects ?on_bound_exceeded:report model model.initial);
      visit model.initial;
      loop model.initial
    | "chaining"->
      let rec loop old=round();tick old;
        let next=Array.fold_left(fun reached event->
          tick reached;
          let successor=apply event reached in
          measure_bfs profile (fun p->p.unions) (fun()->reached ||| successor))old model.image_events in
        if equals old next then old else loop next in loop model.initial
    | "delta-worklist"->
      let reached=ref model.initial and pending=Queue.create() in
      let enqueue states=
        (* Merging whole batches preserves fairness: every queued state is
           eventually presented to every event, including independent ones. *)
        if Queue.length pending>=model.config.batch_limit then begin
          let batches=ref[states] in
          Queue.iter(fun batch->batches:=batch::!batches)pending;Queue.clear pending;
          Queue.push(any !batches)pending;model.metrics.merges<-model.metrics.merges+1
        end else Queue.push states pending;
        model.metrics.queue_peak<-max model.metrics.queue_peak(Queue.length pending) in
      enqueue model.initial;
      while not(Queue.is_empty pending) do
        round();let delta=Queue.pop pending in tick delta;
        Array.iter(fun event->check();let fresh=apply event delta &&& not' !reached in
          if not(equals fresh f) then begin reached:= !reached ||| fresh;enqueue fresh end)model.image_events
      done; !reached
    | _->
      let reached=ref model.initial and frontier=ref model.initial in
      (* An image of a checked frontier can only introduce an overflow
         predicate through variables that its firing writes. Dense rounds
         go back to one full check on the next frontier. Native shortcuts
         can add images outside this callback, so keep their full checks. *)
      let incremental=ref(model.filter_frontier && Option.is_none and_exists_bounded &&
        Option.is_some model.reduction && Option.is_none model.relation_partitions) in
      let frontier_checked=ref false in
      let report=Option.map(fun callback witness->callback witness;incremental:=false)on_bound_exceeded in
      let check_successor=if !incremental then overflow_after_image ~check ?profile ?intersects ?on_bound_exceeded:report model
        else fun ?shortcut:_ _ _->() in
      let incremental_budget=Array.fold_left(fun n event->
        if equals f event.overflow then n else n+1)0 model.explore_events / 2 in
      let group_guards=if model.filter_frontier then
        Some(Array.map(fun group->
          defer(fun ()->check(); any (Array.to_list(Array.map(fun event->event.guard)group))))
          model.event_groups)
        else None in
      let shortcuts=defer(fun ()->match and_exists_bounded with
          | None -> []
          | Some and_exists_bounded -> make_loop_shortcuts ~check ~and_exists_bounded
              ~shortcut_budget ~variable_limit:shortcut_variable_limit model) in
      let jump states =
        let pending=List.filter (fun (_,_,used) -> not !used) (Deferred.force shortcuts) in
        let small_frontier () =
          try count_nodes states<=shortcut_node_limit with Out_of_memory -> false in
        if pending=[] || not (small_frontier ()) then [] else
        (* Try largest powers first. Queue the final endpoint of each chain
           for ordinary exploration. Earlier endpoints can prove witnesses. *)
        List.filter_map (fun (image,powers,used) ->
            let current=ref states in
            List.iter (fun power ->
                model.metrics.shortcut_images<-model.metrics.shortcut_images+1;
                let result=try image !current power with Out_of_memory -> None in
                match result with
                | Some next when not (equals next f || equals next !current) ->
                  current:=next;
                  used:=true;
                  on_states next
                | _ -> ()) powers;
            if !used then Some !current else None) pending in
      let add_shortcuts successors states =
        match and_exists_bounded with
        | None -> successors
        | Some bounded ->
          List.fold_left (fun successors endpoint ->
              check ();
              try
                match shortcut_budget(fun()->bounded ~work:shortcut_work_limit VarsSet.empty
                        (not' successors) (not' endpoint)) with
                | Some complement -> not' complement
                | None -> successors
              with Out_of_memory -> successors) successors (jump states) in
      while not(equals !frontier f) do
        round();check();
        if not !frontier_checked then
          measure_overflow(fun()->check_overflow ~check ?profile ?intersects ?on_bound_exceeded:report model !frontier);
        visit !frontier;
        Option.iter(fun sample->measure_bfs profile (fun p->p.frontier_probe)
          (fun()->sample !reached !frontier))on_frontier;
        let source=if model.config.strategy="bfs-reached" then !reached else !frontier in
        let all_images_checked=ref !incremental and checked_before=model.metrics.overflow_predicates in
        let on_image event states=
          if !all_images_checked then begin
            measure_overflow(fun()->check_successor event states);
            if not !incremental || model.metrics.overflow_predicates-checked_before>incremental_budget then
              all_images_checked:=false
          end in
        let successors=match model.reduction with
          | None->post ?profile ?group_guards ~check model source
          | Some _->post_valid ?profile ?group_guards ~check ~on_image model source in
        frontier_checked:= !all_images_checked;
        let successors=
          if model.metrics.rounds<=4 || model.metrics.rounds mod 32=0 then
            add_shortcuts successors !frontier
          else successors in
        let next=measure_bfs profile (fun p->p.frontier_filter) (fun()->successors &&& not' !reached) in
        reached:=measure_bfs profile (fun p->p.unions) (fun()-> !reached ||| next);
        frontier:=next
      done; !reached
  type phase_transfer = {
    quotient_root:B.t;
    quotient_key:int list list;
    expand_quotient:B.t -> B.t;
  }

  type phase_closure = {
    compact_root:B.t;
    compact_vars:int list;
    restore:unit -> B.t;
    translate:B.t -> B.t;
    count_states:unit -> Z.t;
    count_where:B.t -> Z.t;
    intersects_where:B.t -> bool;
    transfer_quotient:reads:B.t list -> writes:VarsSet.t -> (B.t -> B.t) -> phase_transfer option;
    auxiliary_details:(string * Yojson.Safe.t) list;
  }

  type additive_counter = { place:int; bits:int list; cap:Z.t; counter:Reduction.counter }
  type local_certificate = {
    class_id:int;
    patterns:bool list array;
    edges:(int * Z.t list) list array;
    closures:((int * Z.t list) list * int list) list;
    terminal:int;
    pruned:int;
    complexity:int;
    mutable application_cost:float option;
    mutable application_gain:float option;
  }
  type local_signature = {
    writes:int list;
    increment:Z.t list;
    predicates:B.t list;
  }
  type local_context = {
    support:VarsSet.t;
    local_vars:int list;
    independent:bool;
    private_support:VarsSet.t;
    counters:additive_counter list;
    events:(event * Z.t list) list;
    seed:B.t;
  }
  type auxiliary_root =
    | Packed of B.t
    | Factored of (Z.t list * B.t) list

  type local_encoding = {
    original_patterns:B.t array;
    local_patterns:B.t array;
    local_mask:VarsSet.t;
    target_vars:int list;
    recoding:((B.t -> B.t) * (B.t -> B.t)) option;
    encode_seed:(check:(unit -> unit) -> B.t -> B.t) option;
  }

  type population_member = {
    member_original:VarsSet.t;
    member_encoded:VarsSet.t;
    member_patterns:B.t array;
  }

  type population_block = {
    population_id:int;
    histogram:int list array;
    histogram_mask:VarsSet.t;
    population_members:population_member list;
  }

  type closure_job = {
    advance:check:(unit -> unit) -> unit;
    partial:unit -> auxiliary_root;
    finished:unit -> bool;
    committed:unit -> int;
    increment_cases:int;
  }

  type population_job = {
    population_advance:check:(unit -> unit) -> unit;
    population_finished:unit -> bool;
    population_result:unit -> auxiliary_root;
    population_encodings:local_encoding array;
    population_block:population_block option;
    population_partial:bool;
    population_cases:unit -> int;
    population_orbits:unit -> int;
    population_progress:unit -> int;
  }

  (* A complete graph of the projection of a phase component is a local
     reachability certificate. Its vertices are dense codes for reachable
     combinations of fields. Since every read and write of the component
     lies in the projection, its closure acts independently of the values
     outside the projection. Keep those values correlated with each entry
     code when applying the closure to the full phase seed. *)
  let explore_phase_auxiliary ~check ~budget
      ?(application_budget=fun run->run ~check;true)
      ?retry_application_budget ?(renew_budget=ignore)
      ?(materialization_budget=fun run->run ~check;true)
      ?(compaction_budget=fun _->false)
      ?(population_budget=application_budget)
      ?(persistent_population=false)
      ?(and_exists_many=fun mask root sources->Array.map (and_exists mask root) sources)
      ?(on_compact_closure=ignore)
      ?(on_compaction=ignore) ?(phase_symmetries=[]) ?(phase_fixed=[])
      ?(measure_nodes=fun _->None)
      ?(variable_limit=Config.variable_capacity Config.C68mt) ~intersects ~on_round
      ?(on_auxiliary=fun _ _->()) model =
    let restore_check=check in
    let active=VarsSet.from_list model.vars in
    let by_id=Hashtbl.create (Array.length model.explore_events) in
    Array.iter(fun event->Hashtbl.add by_id event.id event)model.explore_events;
    let transitions=Hashtbl.create (Array.length model.net.transitions) in
    Array.iter(fun (tr:Petri.transition)->Hashtbl.add transitions tr.id tr)model.net.transitions;
    let independent_predicate mask predicate=equals predicate (remove_variables mask predicate) in
    let predicate_support mask event=
      independent_predicate mask event.guard && independent_predicate mask event.overflow &&
      match event.update with
      | Simple update->independent_predicate mask update.condition && independent_predicate mask update.assigned
      | _->true in
    let event_support event =
      let tr=Hashtbl.find transitions event.id in
      let writes=VarsSet.inter active (VarsSet.from_list event.write_set) in
      let declared=VarsSet.inter active (VarsSet.from_list(event.read_support@event.write_set)) in
      let conservative=VarsSet.union declared (VarsSet.inter active (VarsSet.from_list
        (List.concat_map(fun p->model.place_support.(p) @ Array.to_list model.fields.(p).current)
          (Petri.Arcs.touched tr)))) in
      (* Reduced local relations read the old values of their written
         fields and the guard/overflow predicates. The phase may have fixed
         a touched place whose old reconstruction depended on other fields.
         Check these predicates before dropping such conservative reads. *)
      if Option.is_some model.reduction && Config.local_relation model.config then
        if predicate_support (VarsSet.diff active writes) event then writes
        else if predicate_support (VarsSet.diff active declared) event then declared
        else conservative
      else conservative in
    let components=Option.value ~default:[] model.phase_components |> List.map(fun(first,past)->
      check();
      let events=Array.sub model.event_groups first (past-first) |> Array.to_list
        |> List.concat_map Array.to_list
        |> List.concat_map(fun event->event.provenance)
        |> List.sort_uniq String.compare |> List.map(Hashtbl.find by_id) in
      let support=List.fold_left(fun support event->check();
        VarsSet.union support (event_support event))VarsSet.empty events in
      first,past,events,support) in
    let uses=Hashtbl.create (List.length model.vars) in
    let written=Array.fold_left(fun written event->
      VarsSet.union written (VarsSet.from_list event.write_set))VarsSet.empty model.explore_events in
    List.iter(fun(_,_,_,support)->VarsSet.iter(fun v->
      Hashtbl.replace uses v (1+Option.value ~default:0 (Hashtbl.find_opt uses v)))support)components;
    (* An additive field must have a certified bound, no internal reader
       and no guard or overflow predicate depending on its old value.
       Arithmetic on a stored binary counter is independent of the other
       stored fields of the transition. *)
    let additive=match model.reduction with
      | Some reduction when model.config.encoding="binary"->
        let read=Array.make (Array.length model.net.places) false in
        let decreasing=Array.make (Array.length model.net.places) false in
        Array.iter(fun event->
          check();
          let tr=Hashtbl.find transitions event.id in
          List.iter(fun(p,_)->read.(p)<-true)tr.Petri.pre;
          List.iter(fun(p,d)->if Z.sign d<0 then decreasing.(p)<-true)tr.delta)model.explore_events;
        Array.to_list(Reduction.groups reduction) |> List.filter_map(fun group->
          check();
          let p=group.Reduction.places.(0) in
          let all_bits=Array.to_list model.fields.(p).current in
          let bits=List.filter(fun v->VarsSet.mem v active)all_bits in
          if group.kind<>Reduction.Counter || read.(p) || decreasing.(p) ||
             not (Reduction.invariant_bounds reduction).(p) || bits=[] ||
             bits<>List.take (List.length bits) all_bits ||
             not(List.exists(fun v->Option.value ~default:0 (Hashtbl.find_opt uses v)>1)bits)
          then None else
          let mask=VarsSet.from_list bits in
          let independent event=check();
            equals event.guard (remove_variables mask event.guard) &&
            equals event.overflow (remove_variables mask event.overflow) in
          if List.for_all(fun(_,_,events,support)->
            VarsSet.disjoint mask support || List.for_all independent events)components then
            let counter=(Reduction.counters reduction).(p) in
            let cap=Z.min (Reduction.counter_bound counter model.bounds.(p))
              (Z.pred(Z.shift_left Z.one(List.length bits))) in
            Some {place=p;bits;cap;counter}
          else None)
      | _->[] in
    let additive_mask=VarsSet.from_list(List.concat_map(fun counter->counter.bits)additive) in
    let shared=Hashtbl.fold(fun v count shared->
      if count>1 then VarsSet.add v shared else shared)uses VarsSet.empty in
    let shared=VarsSet.diff shared additive_mask in
    let shared_written=VarsSet.inter shared written in
    (* Encoded fields may straddle otherwise independent Petri components.
       Close connected clusters together, excluding additive outputs which
       can instead be accumulated as integers. The bounded proof below
       determines whether a merged local graph is tractable; preserve the
       original groups for a retry if it is not. *)
    let clusters=Hashtbl.create 32 in
    let supports=Array.of_list(List.map(fun(_,_,_,support)->
      VarsSet.elements(VarsSet.inter support shared_written))components) in
    let labels=Event_components.labels ~check ~vertices:model.required_variables supports in
    List.iteri(fun i component->
      let label=if supports.(i)=[] then -(i+1) else labels.(i) in
      Hashtbl.replace clusters label (component::Option.value ~default:[] (Hashtbl.find_opt clusters label)))components;
    let clusters=Hashtbl.to_seq_values clusters |> Seq.map List.rev |> List.of_seq |>
      List.sort(fun a b->let first (i,_,_,_)=i in compare (first(List.hd a)) (first(List.hd b))) in
    let original_components=List.length components in
    let fallback_ranges=Hashtbl.create 32 and fallback_members=Hashtbl.create 32 in
    let offset=ref 0 and groups=ref [] in
    let components=List.map(fun cluster->
      let first= !offset in
      let ranges=List.map(fun(a,b,_,_)->
        let start= !offset in offset:=start+b-a;
        groups:=Array.sub model.event_groups a (b-a)::!groups;
        start,!offset)cluster in
      let past= !offset in
      Hashtbl.add fallback_ranges (first,past) ranges;
      if List.length cluster>1 then Hashtbl.add fallback_members (first,past)
        (List.map2(fun(_,_,events,support)(a,b)->a,b,events,support)cluster ranges);
      let events=List.concat_map(fun(_,_,events,_)->events)cluster in
      let support=List.fold_left(fun set (_,_,_,support)->VarsSet.union set support)VarsSet.empty cluster in
      first,past,events,support)clusters in
    let model=if Option.is_none model.phase_components then model else
      {model with event_groups=Array.concat(List.rev !groups);
        phase_components=Some(List.map(fun(a,b,_,_)->a,b)components)} in
    Hashtbl.clear uses;
    List.iter(fun(_,_,_,support)->VarsSet.iter(fun v->
      Hashtbl.replace uses v (1+Option.value ~default:0 (Hashtbl.find_opt uses v)))support)components;
    let shared=Hashtbl.fold(fun v count shared->
      if count>1 then VarsSet.add v shared else shared)uses VarsSet.empty |> fun set->VarsSet.diff set additive_mask in
    let shared_written=VarsSet.inter shared written in
    let shared_read_only=VarsSet.diff shared written in
    let independent support=VarsSet.disjoint shared_written support in
    let component_counters support=List.filter(fun counter->
      List.exists(fun v->VarsSet.mem v support)counter.bits)additive in
    let shape events support=
      VarsSet.cardinal(VarsSet.diff support additive_mask),List.length events,
      List.map(fun c->c.cap)(component_counters support) in
    let shapes=Hashtbl.create 32 in
    let register_shape (_,_,events,support)=
      let key=shape events support in
      Hashtbl.replace shapes key (1+Option.value ~default:0 (Hashtbl.find_opt shapes key)) in
    List.iter register_shape components;
    Hashtbl.iter(fun _ members->List.iter register_shape members)fallback_members;
    let root=ref (Packed model.initial) and variables=ref active and restore=ref [] and translate=ref [] in
    let populations=ref [] and decoding_supports=ref [] in
    let next_population_variable=ref model.required_variables in
    (* Each application preserves its exact correlations inside every
       counter slice, even if other encoded component supports overlap.
       Keep the binary representation for large counter products. *)
    let can_factor=additive<>[] &&
      Z.leq (List.fold_left(fun size c->Z.mul size (Z.succ c.cap))Z.one additive) (Z.of_int 256) in
    let counter_cube values=all(List.concat(List.map2(fun counter value->
      List.mapi(fun bit v->assertvar v (Z.testbit value bit))counter.bits)additive values)) in
    let materialize ~check = function
      | Packed root->root
      | Factored slices->List.fold_left(fun root (values,slice)->
        check();root ||| (slice &&& counter_cube values))f slices in
    let diagrams = function Packed root->[root] | Factored slices->List.map snd slices in
    let project_seed ~check support =
      let mask=VarsSet.diff !variables support in
      List.fold_left(fun result diagram->
        check();result ||| remove_variables mask diagram)f (diagrams !root) in
    let attempted=ref 0 and proved=ref 0 and codes=ref 0 and removed=ref 0
    and absorbing=ref 0 and excluded=ref 0 and seconds=ref 0.
    and weighted=ref 0 and increments=ref 0
    and discovered=ref 0 and rebuilt=ref 0 and reused=ref 0
    and proof_seconds=ref 0. and application_seconds=ref 0.
    and application_attempts=ref 0 and application_retries=ref 0
    and application_expired=ref 0 and application_skipped=ref 0
    and application_inconclusive=ref 0
    and saved_events=ref 0 and saved_nodes=ref 0
    and measured_applications=ref 0 and slice_applications=ref 0 and peak_slices=ref 0
    and materialization_seconds=ref 0. and rolled_back=ref 0
    and weighted_certificates=ref 0 and weighted_attempts=ref 0
    and revalidated=ref 0 and reproved=ref 0
    and resumed_jobs=ref 0 and partial_jobs=ref 0 and retained_images=ref 0
    and compact_pending_count=ref 0 and compact_fallback_closed=ref 0 and compact_fallback_rounds=ref 0
    and compact_only=ref 0 and precompacted=ref 0 and compaction_seconds=ref 0.
    and symmetry_groups=ref 0 and symmetry_members=ref 0
    and symmetry_attempts=ref 0 and symmetry_orbits=ref 0
    and symmetry_expired=ref 0 and symmetry_inconclusive=ref 0
    and symmetry_incomplete_orbits=ref 0 and symmetry_splits=ref 0
    and permutation_attempts=ref 0 and permutation_hits=ref 0
    and population_resumes=ref 0 and shared_orbits=ref 0 and post_compact_attempts=ref 0
    and population_capacity_growths=ref 0 and population_memory_stops=ref 0
    and population_memo_roots_peak=ref 0 and population_table_peak=ref 0
    and population_partial_fallbacks=ref 0 and population_retry_certificates=ref 0
    and population_partial_retained=ref 0
    and persistent_groups=ref 0 and population_saved_bits=ref 0 in
    let cache=Hashtbl.create 32 in
    let next_certificate=ref 0 in
    let allocated=VarsSet.union active (VarsSet.from_list(List.init model.required_variables Fun.id)) in
    let remaining=ref [] in
    let details ()=["phase_auxiliary_candidates",`Int !attempted;
      "phase_auxiliary_proved",`Int !proved;
      "phase_auxiliary_local_states",`Int !codes;
      "phase_auxiliary_absorbing_states",`Int !absorbing;
      "phase_auxiliary_excluded_events",`Int !excluded;
      "phase_auxiliary_bits_removed",`Int !removed;
      "phase_auxiliary_seconds",`Float !seconds;
      "phase_auxiliary_certificates",`Int !discovered;
      "phase_auxiliary_certificates_built",`Int !rebuilt;
      "phase_auxiliary_cache_hits",`Int !reused;
      "phase_auxiliary_proof_seconds",`Float !proof_seconds;
      "phase_auxiliary_application_seconds",`Float !application_seconds;
      "phase_auxiliary_application_attempts",`Int !application_attempts;
      "phase_auxiliary_application_abandoned",`Int(!discovered- !proved);
      "phase_auxiliary_application_retries",`Int !application_retries;
      "phase_auxiliary_application_expired",`Int !application_expired;
      "phase_auxiliary_application_skipped",`Int !application_skipped;
      "phase_auxiliary_application_inconclusive",`Int !application_inconclusive;
      "phase_auxiliary_resumed_jobs",`Int !resumed_jobs;
      "phase_auxiliary_partial_jobs",`Int !partial_jobs;
      "phase_auxiliary_retained_images",`Int !retained_images;
      "phase_auxiliary_compact_pending",`Int !compact_pending_count;
      "phase_auxiliary_compact_fallback_closed",`Int !compact_fallback_closed;
      "phase_auxiliary_compact_fallback_rounds",`Int !compact_fallback_rounds;
      "phase_auxiliary_compaction_only",`Int !compact_only;
      "phase_auxiliary_precompacted",`Int !precompacted;
      "phase_auxiliary_compaction_seconds",`Float !compaction_seconds;
      "phase_auxiliary_symmetry_groups",`Int !symmetry_groups;
      "phase_auxiliary_symmetry_members",`Int !symmetry_members;
      "phase_auxiliary_symmetry_attempts",`Int !symmetry_attempts;
      "phase_auxiliary_symmetry_orbits",`Int !symmetry_orbits;
      "phase_auxiliary_symmetry_expired",`Int !symmetry_expired;
      "phase_auxiliary_symmetry_inconclusive",`Int !symmetry_inconclusive;
      "phase_auxiliary_symmetry_incomplete_orbits",`Int !symmetry_incomplete_orbits;
      "phase_auxiliary_symmetry_splits",`Int !symmetry_splits;
      "phase_auxiliary_population_resumes",`Int !population_resumes;
      "phase_auxiliary_shared_orbits",`Int !shared_orbits;
      "phase_auxiliary_population_capacity_growths",`Int !population_capacity_growths;
      "phase_auxiliary_population_memory_stops",`Int !population_memory_stops;
      "phase_auxiliary_population_memo_roots_peak",`Int !population_memo_roots_peak;
      "phase_auxiliary_population_table_peak",`Int !population_table_peak;
      "phase_auxiliary_population_partial_fallbacks",`Int !population_partial_fallbacks;
      "phase_auxiliary_population_retry_certificates",`Int !population_retry_certificates;
      "phase_auxiliary_population_partial_retained",`Int !population_partial_retained;
      "phase_auxiliary_persistent_populations",`Int !persistent_groups;
      "phase_auxiliary_population_bits_removed",`Int !population_saved_bits;
      "phase_auxiliary_post_compact_attempts",`Int !post_compact_attempts;
      "phase_auxiliary_permutation_attempts",`Int !permutation_attempts;
      "phase_auxiliary_permutation_hits",`Int !permutation_hits;
      "phase_auxiliary_closed_events",`Int !saved_events;
      "phase_auxiliary_nodes_removed",`Int !saved_nodes;
      "phase_auxiliary_measured_applications",`Int !measured_applications;
      "phase_auxiliary_factored_applications",`Int !slice_applications;
      "phase_auxiliary_peak_counter_slices",`Int !peak_slices;
      "phase_auxiliary_materialization_seconds",`Float !materialization_seconds;
      "phase_auxiliary_factorization_rolled_back",`Int !rolled_back;
      "phase_auxiliary_factorization_eligible",`Bool can_factor;
      "phase_auxiliary_merged_components",`Int(original_components-List.length components);
      "phase_auxiliary_components_after_merge",`Int(List.length components);
      "phase_auxiliary_independent_components",`Int(List.fold_left(fun n (_,_,_,support)->
        if independent support then n+1 else n)0 components);
      "phase_auxiliary_shared_read_only_bits",`Int(VarsSet.cardinal shared_read_only);
      "phase_auxiliary_shared_written_bits",`Int(VarsSet.cardinal shared_written);
      "phase_auxiliary_weighted_certificates",`Int !weighted_certificates;
      "phase_auxiliary_weighted_attempts",`Int !weighted_attempts;
      "phase_auxiliary_revalidated_certificates",`Int !revalidated;
      "phase_auxiliary_reproved_certificates",`Int !reproved;
      "phase_auxiliary_shared_counters",`List(List.map(fun c->`String model.net.places.(c.place).id)additive);
      "phase_auxiliary_weighted_components",`Int !weighted;
      "phase_auxiliary_increment_cases",`Int !increments;
      "phase_auxiliary_fallback_components",`Int(List.length !remaining)] in
    let exception Inconclusive in
    let exception Population_memory in
    let context ~check ~force_dependent events support =
      check();
      let counters=component_counters support in
      let support=VarsSet.diff support additive_mask in
      let increment event=
        let tr=Hashtbl.find transitions event.id in
        List.map(fun c->Reduction.counter_delta c.counter (Petri.delta tr c.place))counters in
      let events=List.map(fun event->event,increment event)events in
      let local_vars=VarsSet.elements support |> List.sort Int.compare in
      let outside=VarsSet.diff active support in
      let independent=not force_dependent && independent support in
      let private_support=if independent then VarsSet.diff support shared_read_only else support in
      (* Shared read-only fields remain part of the certificate and are
         never recoded. Independent projections retain their entry set. *)
      let seed=if independent then remove_variables outside model.initial
        else project_seed ~check support in
      (* Verify the guard/overflow dependency as well as the structural
         support. Relational updates only use the changed stored fields. *)
      List.iter(fun (event,_)->check();
        if not(equals event.guard (remove_variables outside event.guard)) ||
           not(equals event.overflow (remove_variables outside event.overflow)) then
          raise Inconclusive)events;
      {support;local_vars;independent;private_support;counters;events;seed} in
    (* Normalize the projected transition semantics, including the entry
       set, under the order-preserving renaming of local coordinates.
       Fixed assignments have a cheap signature. For a relational update,
       snapshot its written input bits and take an actual projected image
       to verify the complete input/output relation. *)
    let signature ~check ctx =
      let width=List.length ctx.local_vars in
      let positions=List.mapi(fun i v->v,i)ctx.local_vars in
      let rename=VarsMap.from_list positions in
      let outside=VarsSet.diff allocated ctx.support in
      let normalize diagram=
        if not(equals diagram (remove_variables outside diagram)) then raise Inconclusive;
        rename_variables rename diagram in
      let events=List.map(fun(event,increment)->
        check();
        let written=List.filter(fun v->VarsSet.mem v ctx.support)event.write_set
          |> List.sort_uniq Int.compare in
        let writes=List.map(fun v->VarsMap.find v rename)written in
        let predicates=match event.update with
          | Simple update->
            [normalize update.condition;
             normalize (remove_variables additive_mask update.assigned)]
          | _->
            let first=model.required_variables in
            if first+List.length written>variable_limit then raise Inconclusive;
            let copies=List.mapi(fun i v->v,first+i)written in
            let identity=all(List.map(fun(v,w)->equal_var v w)copies) in
            let relation=remove_variables additive_mask (image model event identity) in
            if not(equals relation (remove_variables outside relation)) then raise Inconclusive;
            let renaming=VarsMap.from_list(positions@List.mapi(fun i (_,v)->v,width+i)copies) in
            [rename_variables renaming relation] in
        {writes;increment;predicates=normalize event.guard::normalize event.overflow::predicates})ctx.events in
      normalize ctx.seed,events in
    let same_signature (seed,events) (other,peers) =
      let same a b=a.writes=b.writes && a.increment=b.increment &&
        List.length a.predicates=List.length b.predicates && List.for_all2 equals a.predicates b.predicates in
      let rec match_events events peers=match events with
        | []->peers=[]
        | event::rest->
          match List.find_index(same event)peers with
          | None->false
          | Some i->match_events rest (List.filteri(fun j _->i<>j)peers) in
      equals seed other && match_events events peers in
    let discover ~check ctx =
      let {local_vars;counters;events;seed;_}=ctx in
      let zero=List.map(fun _->Z.zero)counters in
      let cube bindings=all(List.map(fun(v,value)->assertvar v value)bindings) in
      let vertices=Hashtbl.create 32 and nodes=Hashtbl.create 32 in
      let queue=Queue.create () in
      let intern bindings=
        check();
        let bindings=List.sort compare bindings in
        match Hashtbl.find_opt vertices bindings with
        | Some code->code
        | None->
          let code=Hashtbl.length vertices in
          if code>=4096 then raise Inconclusive;
          Hashtbl.add vertices bindings code;
          Hashtbl.add nodes code (bindings,cube bindings,[]);
          Queue.add code queue;
          code in
        let entries=ref [] in
        iter(fun bindings->entries:=intern bindings::!entries)local_vars seed;
        if !entries=[] then raise Inconclusive;
        let enabled=Hashtbl.create (List.length events) in
        while not(Queue.is_empty queue) do
          check();
          let code=Queue.take queue in
          let bindings,source,_=Hashtbl.find nodes code in
          let edges=List.concat_map(fun (event,increment)->
            check();
            if intersects source event.overflow then raise Inconclusive;
            if not(intersects source event.guard) then [] else begin
              let successor=remove_variables additive_mask (image model event source) in
              let targets=ref [] in
              iter(fun bindings->targets:=(intern bindings,increment)::!targets)local_vars successor;
              if !targets<>[] then Hashtbl.replace enabled event.id ();
              !targets
            end)events |> List.sort_uniq compare in
          Hashtbl.replace nodes code (bindings,source,edges)
        done;
        let size=Hashtbl.length nodes in
        let graph=Array.init size (Hashtbl.find nodes) in
        let groups=Hashtbl.create 16 in
        List.iter(fun entry->
          let seen=Hashtbl.create size and pending=Queue.create () in
          let add ((_,delta) as state)=
            if List.exists2(fun c d->Z.gt d c.cap)counters delta then raise Inconclusive;
            if not(Hashtbl.mem seen state) then begin
              if Hashtbl.length seen>=4096 then raise Inconclusive;
              Hashtbl.add seen state ();Queue.add state pending
            end in
          add(entry,zero);
          while not(Queue.is_empty pending) do
            check();let code,delta=Queue.take pending in
            let _,_,edges=graph.(code) in
            List.iter(fun(target,change)->add(target,List.map2 Z.add delta change))edges
          done;
          let reachable=Hashtbl.to_seq_keys seen |> List.of_seq |> List.sort compare in
          let previous=Option.value ~default:[] (Hashtbl.find_opt groups reachable) in
          Hashtbl.replace groups reachable (entry::previous))!entries;
        let terminal=Array.fold_left(fun total (code,(_,_,edges))->
          if List.for_all(fun(target,delta)->target=code && delta=zero)edges then total+1 else total)0
          (Array.mapi(fun code node->code,node)graph) in
        let class_id= !next_certificate in incr next_certificate;
        {class_id;patterns=Array.map(fun(bindings,_,_)->List.map snd bindings)graph;
         edges=Array.map(fun(_,_,edges)->edges)graph;
         closures=Hashtbl.to_seq groups |> List.of_seq |> List.sort compare;
         terminal;pruned=List.length events-Hashtbl.length enabled;
         complexity=Hashtbl.fold(fun targets _ total->total+1+List.length targets)groups 0;
         application_cost=None;application_gain=None} in
    (* The phase stabilizer acts on original place indices, independently
       of the numerical order chosen for their stored fields. Link complete
       local transition sets under those certified permutations. *)
    let event_signature map events=
      let arcs arcs=List.map(fun(p,w)->map p,w)arcs |> List.sort compare in
      List.map(fun event->
        let tr=Hashtbl.find transitions event.id in arcs tr.pre,arcs tr.post)events |> List.sort compare in
    let links=Hashtbl.create 32 and sources=Hashtbl.create 32 in
    let place_count=Array.length model.net.places in
    if phase_symmetries<>[] then begin
      let classes=Hashtbl.create 32 in
      List.iter(fun(a,b,events,support)->check();
        if independent support then begin
          let signature=event_signature Fun.id events in
          Hashtbl.replace classes signature ((a,b)::Option.value ~default:[](Hashtbl.find_opt classes signature))
        end)components;
      List.iter(fun(a,b,events,support)->check();
        if independent support then begin
          let peers=List.filter_map(fun map->
            check();
            match Hashtbl.find_opt classes (event_signature (Array.get map) events) with
            | Some [peer] when peer<>(a,b)->Some(peer,map)
            | _->None)phase_symmetries in
          Hashtbl.replace links (a,b) peers
        end)components
    end;
    let register_symmetry range ctx certificate =
      if ctx.independent && Hashtbl.mem links range && not(Hashtbl.mem sources range) then begin
        let identity=Array.init place_count Fun.id in
        let seen=Hashtbl.create 32 and queue=Queue.create () in
        Hashtbl.add seen range ();Queue.add (range,identity) queue;
        while not(Queue.is_empty queue) do
          check();
          let current,map=Queue.take queue in
          List.iter(fun(peer,permutation)->
            if not(Hashtbl.mem seen peer) then begin
              let composed=Array.map(Array.get permutation)map in
              Hashtbl.add seen peer ();
              if not(Hashtbl.mem sources peer) then Hashtbl.add sources peer (ctx,certificate,composed);
              Queue.add(peer,composed)queue
            end)(Option.value ~default:[](Hashtbl.find_opt links current))
        done
      end in
    let fixed=VarsMap.from_list phase_fixed in
    let transport ~check source certificate target permutation =
      incr permutation_attempts;
      if not(source.independent && target.independent) || not(Config.local_relation model.config) ||
         model.config.encoding<>"binary" then raise Inconclusive;
      let reduction=match model.reduction with Some r->r | None->raise Inconclusive in
      let groups=Reduction.groups reduction and counters=Reduction.counters reduction in
      let group_of=Array.make place_count (-1) in
      Array.iteri(fun i group->Array.iter(fun p->group_of.(p)<-i)group.Reduction.places)groups;
      let counter_key map c=map c.place,c.cap,c.counter.Reduction.step,c.counter.residue in
      if List.map(counter_key (Array.get permutation))source.counters<>
         List.map(counter_key Fun.id)target.counters then raise Inconclusive;
      let members g=Array.to_list g.Reduction.places |> List.sort Int.compare in
      let local_bits group=Array.to_list model.fields.(group.Reduction.places.(0)).current in
      let cover_source=ref VarsSet.empty and cover_target=ref VarsSet.empty in
      let transfers=Array.to_list groups |> List.filter_map(fun group->
        check();
        let original=local_bits group in
        let source_bits=VarsSet.inter active (VarsSet.from_list original) in
        if VarsSet.disjoint source_bits source.support then None else begin
          let peer=group_of.(permutation.(group.places.(0))) in
          if peer<0 then raise Inconclusive;
          let peer=groups.(peer) in
          let destination=local_bits peer in
          let target_bits=VarsSet.inter active (VarsSet.from_list destination) in
          if not(VarsSet.subset source_bits source.support && VarsSet.subset target_bits target.support) ||
             group.kind<>peer.kind || group.exact<>peer.exact ||
             (List.map(Array.get permutation)(members group) |> List.sort Int.compare)<>members peer ||
             not(List.for_all(fun v->VarsSet.mem v source_bits || VarsMap.mem v fixed)original) ||
             not(List.for_all(fun v->VarsSet.mem v target_bits || VarsMap.mem v fixed)destination)
          then raise Inconclusive;
          cover_source:=VarsSet.union !cover_source source_bits;
          cover_target:=VarsSet.union !cover_target target_bits;
          let map_code=match group.kind with
            | Reduction.Counter->
              let a=counters.(group.places.(0)) and b=counters.(peer.places.(0)) in
              if not(Z.equal a.step b.step && Z.equal a.residue b.residue) then raise Inconclusive;
              Fun.id
            | Reduction.Exclusive->
              let offset=if group.exact then 0 else 1 in
              let codes=Array.map(fun p->
                match Array.find_index((=)permutation.(p))peer.places with
                | Some i->Z.of_int(i+offset) | None->raise Inconclusive)group.places in
              fun code->
                if offset=1 && Z.equal code Z.zero then Z.zero else
                let index=Z.sub code (Z.of_int offset) in
                if Z.sign index<0 || Z.geq index (Z.of_int(Array.length codes)) then raise Inconclusive;
                codes.(Z.to_int index) in
          Some(original,destination,map_code)
        end) in
      if not(VarsSet.equal !cover_source source.support && VarsSet.equal !cover_target target.support) then
        raise Inconclusive;
      let patterns=Array.map(fun pattern->
        check();
        let bindings=VarsMap.from_list(List.combine source.local_vars pattern) in
        let mapped=List.fold_left(fun mapped (original,destination,map_code)->
          let _,code=List.fold_left(fun(bit,code)v->
            let value=match VarsMap.find_opt v bindings with Some value->value | None->VarsMap.find v fixed in
            bit+1,(if value then Z.logor code (Z.shift_left Z.one bit) else code))(0,Z.zero)original in
          let code=map_code code in
          if Z.numbits code>List.length destination then raise Inconclusive;
          List.fold_left(fun mapped (bit,v)->
            let value=Z.testbit code bit in
            if VarsSet.mem v target.support then VarsMap.add v value mapped
            else if VarsMap.find v fixed=value then mapped else raise Inconclusive)
            mapped (List.mapi(fun bit v->bit,v)destination))VarsMap.empty transfers in
        List.map(fun v->VarsMap.find v mapped)target.local_vars)certificate.patterns in
      if List.length(List.sort_uniq compare (Array.to_list patterns))<>Array.length patterns then raise Inconclusive;
      let cubes=Array.map(fun pattern->all(List.map2 assertvar target.local_vars pattern))patterns in
      let entries=List.concat_map snd certificate.closures in
      if not(equals target.seed (any(List.map(Array.get cubes)entries))) then raise Inconclusive;
      (* The permutation transports the original firings. Check the stored
         one-step images as well, since phase-specific encodings can choose
         different exclusive codes or discard fixed bits. This avoids
         repeating local graph enumeration and weighted transitive closure. *)
      let add table delta root =
        let previous=Option.value ~default:f (Hashtbl.find_opt table delta) in
        Hashtbl.replace table delta (previous ||| root) in
      let enabled=Hashtbl.create (List.length target.events) in
      Array.iteri(fun i cube->
        check();
        let expected=Hashtbl.create 8 and actual=Hashtbl.create 8 in
        List.iter(fun(code,delta)->add expected delta cubes.(code))certificate.edges.(i);
        List.iter(fun(event,delta)->
          check();
          if intersects cube event.overflow then raise Inconclusive;
          if intersects cube event.guard then begin
            let successor=remove_variables additive_mask (image model event cube) in
            if not(equals successor f) then begin
              Hashtbl.replace enabled event.id ();add actual delta successor
            end
          end)target.events;
        if Hashtbl.length expected<>Hashtbl.length actual ||
           not(Hashtbl.fold(fun delta diagram valid->valid &&
             match Hashtbl.find_opt actual delta with Some actual->equals actual diagram | None->false)expected true)
        then raise Inconclusive)cubes;
      incr permutation_hits;
      {certificate with patterns;pruned=List.length target.events-Hashtbl.length enabled} in
    let prove ~check ~force_dependent range events support =
      let ctx=context ~check ~force_dependent events support in
      let transported=if force_dependent then None else
        Option.bind(Hashtbl.find_opt sources range)(fun(source,certificate,permutation)->
          try Some(transport ~check source certificate ctx permutation) with Inconclusive->None) in
      match transported with
      | Some certificate->ctx,certificate,true
      | None->
        let key=shape events support in
        let previous=Option.value ~default:[] (Hashtbl.find_opt cache key) in
        let share=Hashtbl.find shapes key>1 || previous<>[] in
        let signature=if not share then None else try Some(signature ~check ctx) with
          | Inconclusive->None
          | Invalid_argument message when message="Table: invalid variable renaming"->None in
        let certificate,hit=match Option.bind signature (fun sign->
          List.find_opt(fun(other,_)->check();same_signature sign other)previous) with
          | Some(_,certificate)->certificate,true
          | None->
            let certificate=discover ~check ctx in
            Option.iter(fun sign->Hashtbl.replace cache key ((sign,certificate)::previous))signature;
            certificate,false in
        ctx,certificate,hit in
    let make_encoding ~check ctx certificate =
        let {private_support;local_vars;independent;_}=ctx in
        let cube bindings=all(List.map(fun(v,value)->assertvar v value)bindings) in
        let bindings=Array.map(List.combine local_vars)certificate.patterns in
        let old=Array.map cube bindings in
        let size=Array.length old in
        let private_vars=List.filter(fun v->VarsSet.mem v private_support)local_vars in
        let private_codes,width=
          if not independent then [||],List.length private_vars
          else if List.length private_vars=List.length local_vars then
            Array.init size Fun.id,Z.numbits(Z.of_int(size-1))
          else
            let codes=Hashtbl.create size in
            let private_codes=Array.map(fun bindings->
              check();
              let pattern=List.filter_map(fun(v,value)->
                if VarsSet.mem v private_support then Some value else None)bindings in
              match Hashtbl.find_opt codes pattern with
              | Some code->code
              | None->let code=Hashtbl.length codes in Hashtbl.add codes pattern code;code)bindings in
            private_codes,Z.numbits(Z.of_int(Hashtbl.length codes-1)) in
        let compact=independent && width<List.length private_vars in
        let target_vars=if compact then List.take width private_vars else private_vars in
        let targets=if not compact then old else
          Array.mapi(fun i bindings->
            let shared=List.filter(fun(v,_)->not(VarsSet.mem v private_support))bindings in
            let code=Z.of_int private_codes.(i) in
            cube(shared@List.mapi(fun bit v->v,Z.testbit code bit)target_vars))bindings in
        let local_mask=VarsSet.from_list target_vars in
        let remap ~check mask source target root=
          check();
          let projected=and_exists_many mask root source in
          Array.fold_left(fun result (code,base)->
            check();result ||| (base &&& target.(code)))f
            (Array.mapi(fun code base->code,base)projected) in
        let recoding,encode_seed=if not compact then None,None else
          let encode_seed ~check root=remap ~check private_support old targets root in
          let encode root=if equals root (remove_variables private_support root) then root
            else encode_seed ~check:restore_check root in
          let decode root=remap ~check:restore_check local_mask targets old root in
          Some(decode,encode),Some encode_seed in
        {original_patterns=old;local_patterns=targets;local_mask;target_vars;recoding;encode_seed} in
    let map_root ~check transform = function
      | Packed root->Packed(transform ~check root)
      | Factored slices->Factored(List.map(fun(values,root)->check();values,transform ~check root)slices) in
        (* Shift an existing encoded counter by the exact path increment.
           The two roots keep the carry separated while visiting its bits
           from least to most significant, preserving all other variables. *)
    let shift_bits ~check bits cap amount root =
          if Z.equal amount Z.zero then root else
          let low=ref root and high=ref f in
          List.iteri(fun bit v->
            check();
            let one=Z.testbit amount bit in
            let same,flip=if one then !high,!low else !low,!high in
            let set=polarity_flip [v] (flip &&& assertfalse v) in
            let clear=polarity_flip [v] (flip &&& asserttrue v) in
            low:=(if one then set else same ||| set);
            high:=(if one then same ||| clear else clear))bits;
          let result,overflow=if Z.sign amount<0 then !high,!low else !low,!high in
          if not(equals overflow f) then raise Inconclusive;
          let limit=bits_le (Array.of_list(List.map asserttrue bits)) cap in
          if intersects result (not' limit) then raise Inconclusive;
          result in
    let shift ~check counter amount root=shift_bits ~check counter.bits counter.cap amount root in
    let split ~check packed =
          let counter_vars=VarsSet.elements additive_mask in
          let projection=remove_variables (VarsSet.diff !variables additive_mask) packed in
          let entries=ref [] in
          iter(fun bindings->
            check();
            let values=List.map(fun counter->
              List.fold_left (fun (bit,value) v->
                bit+1,(if List.assoc v bindings then Z.logor value (Z.shift_left Z.one bit) else value))
                (0,Z.zero)counter.bits |> snd)additive in
            let cube=all(List.map(fun(v,value)->assertvar v value)bindings) in
            entries:=(values,cube)::!entries)counter_vars projection;
          let entries=Array.of_list(List.rev !entries) in
          let slices=and_exists_many additive_mask packed (Array.map snd entries) in
          Array.to_list(Array.mapi(fun i slice->fst entries.(i),slice)slices)
          |> List.filter(fun(_,slice)->not(equals slice f)) in
    let histogram_value bits value=
      all(List.mapi(fun bit v->assertvar v (Z.testbit (Z.of_int value)bit))bits) in
    let expand_member ~check block member root =
      let cap=Z.of_int(List.length block.population_members) in
      Array.fold_left(fun result (code,pattern)->
        check();
        let bits=block.histogram.(code) in
        let positive=not'(histogram_value bits 0) in
        let source=root &&& positive in
        if equals source f then result else
          result ||| (shift_bits ~check bits cap Z.minus_one source &&& pattern))f
        (Array.mapi(fun code pattern->code,pattern)member.member_patterns) in
    let expand_block ~check root block =
      let root=List.fold_left(fun root member->expand_member ~check block member root)
        root block.population_members in
      remove_variables block.histogram_mask root in
    let expand_populations ~check blocks root=List.fold_left(expand_block ~check)root blocks in
    let weighted_count ~check blocks vars root =
      if blocks=[] then Z.of_string(count_exact (VarsSet.elements vars)root) else
      let blocks=Array.of_list blocks in
      let ordinary=Array.fold_left(fun vars block->VarsSet.diff vars block.histogram_mask)vars blocks
        |>VarsSet.elements in
      let module Memo=Hashtbl.Make(struct
        type t=int * int * int * B.t
        let equal (a,b,c,x)(d,e,f,y)=a=d && b=e && c=f && B.equals x y
        let hash=Hashtbl.hash
      end) in
      let memo=Memo.create 256 in
      let rec visit group index remaining root =
        check();
        if equals root f then Z.zero else
        if group=Array.length blocks then Z.of_string(count_exact ordinary root)
        else
          let key=group,index,remaining,root in
          match Memo.find_opt memo key with
          | Some answer->answer
          | None->
            let block=blocks.(group) in
            let answer=if index=Array.length block.histogram then
              if remaining<>0 then Z.zero else
              let next=group+1 in
              visit next 0 (if next=Array.length blocks then 0 else List.length blocks.(next).population_members)root
            else
              let bits=block.histogram.(index) in
              let mask=VarsSet.from_list bits in
              let candidates=if index=Array.length block.histogram-1 then [|remaining|]
                else Array.init (remaining+1) Fun.id in
              let children=and_exists_many mask root (Array.map (histogram_value bits) candidates) in
              let sum=ref Z.zero and choose=ref Z.one in
              for n=0 to remaining do
                check();
                if index<Array.length block.histogram-1 || n=remaining then begin
                  let child=children.(if Array.length candidates=1 then 0 else n) in
                  sum:=Z.add !sum (Z.mul !choose (visit group (index+1) (remaining-n) child))
                end;
                if n<remaining then
                  choose:=Z.divexact (Z.mul !choose (Z.of_int(remaining-n))) (Z.of_int(n+1))
              done;!sum in
            if Memo.length memo<65536 then Memo.add memo key answer;
            answer in
      visit 0 0 (List.length blocks.(0).population_members)root in
    let compile_groups ~check encoding closures =
      List.map(fun (reachable,entries)->
        check();
        let source=any(List.map(Array.get encoding.local_patterns)entries) in
        let by_increment=Hashtbl.create 8 in
        List.iter(fun(code,delta)->
          check();
          let previous=Option.value ~default:f (Hashtbl.find_opt by_increment delta) in
          Hashtbl.replace by_increment delta (previous ||| encoding.local_patterns.(code)))reachable;
        source,Hashtbl.to_seq by_increment |> List.of_seq |> List.sort(fun(a,_)(b,_)->compare a b))closures in
    (* A job retains its original source, the current source group and the
       accumulated images. Each target commits independently. The source is
       included in the accumulator, so every checkpoint is a reachable
       partial closure in the chosen coordinates. *)
    let start_job ~check ~factor ~counters ~mask ~groups input =
      let input=match input with
        | Packed packed when factor && can_factor && counters<>[]->Factored(split ~check packed)
        | input->input in
      let factored,inputs=match input with
        | Packed packed->false,[None,packed]
        | Factored slices->true,List.map(fun(values,slice)->Some values,slice)slices in
      let groups=if not factored then groups else
        List.map(fun(source,targets)->source,List.map(fun(delta,target)->
          let changes=List.combine counters delta in
          let delta=List.map(fun global->
            match List.find_opt(fun(c,_)->c.place=global.place)changes with
            | Some(_,d)->d | None->Z.zero)additive in
          delta,target)targets)groups in
      let result=Hashtbl.create (List.length inputs) in
      List.iter(fun(key,diagram)->Hashtbl.add result key diagram)inputs;
      let slices=ref inputs and source_groups=ref [] and current=ref None in
      let pending_groups=ref None in
      let committed=ref 0 in
      let rec advance ~check =
        check();
        match !current with
        | Some(key,base,(delta,target)::rest)->
          let destination,shifted=match key with
            | Some values->
              let destination=List.map2 Z.add values delta in
              if List.exists2(fun c value->Z.gt value c.cap)additive destination then raise Inconclusive;
              Some destination,base
            | None->None,List.fold_left2(fun root c amount->shift ~check c amount root)base counters delta in
          let previous=Option.value ~default:f (Hashtbl.find_opt result destination) in
          let next=previous ||| (shifted &&& target) in
          Hashtbl.replace result destination next;
          incr committed;current:=Some(key,base,rest);
          advance ~check
        | Some(_,_,[])->current:=None;advance ~check
        | None->
          match !source_groups with
          | (key,base,targets)::rest->
            source_groups:=rest;
            if not(equals base f) then current:=Some(key,base,targets);
            advance ~check
          | []->match !pending_groups with
            | Some(_,_,[])->pending_groups:=None;advance ~check
            | Some(key,diagram,pending)->
              (* Retain completed groups if a later batch runs out of credit. *)
              let length=min 16 (List.length pending) in
              let batch=Array.of_list(List.take length pending) in
              let bases=and_exists_many mask diagram (Array.map fst batch) in
              source_groups:=Array.to_list(Array.mapi(fun i base->key,base,snd batch.(i))bases);
              pending_groups:=Some(key,diagram,List.drop length pending);
              advance ~check
            | None->match !slices with
              | []->()
              | (key,diagram)::rest->
                pending_groups:=Some(key,diagram,groups);
                slices:=rest;advance ~check in
      let partial ()=if factored then
        Factored (Hashtbl.to_seq result |> Seq.filter_map(fun(key,diagram)->
          Option.map(fun values->values,diagram)key) |> List.of_seq |>
          List.sort(fun(a,_)(b,_)->compare a b))
        else Packed(Hashtbl.find result None) in
      {advance;partial;finished=(fun()-> !slices=[] && !source_groups=[] && Option.is_none !pending_groups && Option.is_none !current);
       committed=(fun()-> !committed);
       increment_cases=List.fold_left(fun n (_,targets)->n+List.length targets)0 groups} in
    let roots_equal left right=match left,right with
      | Packed a,Packed b->equals a b
      | Factored a,Factored b->List.length a=List.length b &&
        List.for_all2(fun (x,a)(y,b)->x=y && equals a b)a b
      | _->false in
    (* Prefer projections with more bits per event. Abandon a proof on its
       own budget and retain the original symbolic component in that case. *)
    let ordered=List.stable_sort(fun(_,_,a,x)(_,_,b,y)->
      Int.compare (VarsSet.cardinal y * max 1 (List.length a))
        (VarsSet.cardinal x * max 1 (List.length b)))components in
    let candidates=ref [] and deferred=ref [] in
    let factored_ranges=ref [] and rollback=ref (fun()->()) in
    let current_nodes=ref None in
    let structural_gain ctx certificate =
      let compact_bits=if ctx.independent then
        max 0 (VarsSet.cardinal ctx.private_support-Z.numbits(Z.of_int(Array.length certificate.patterns-1)))
        else 0 in
      float_of_int(List.length ctx.events)/.float_of_int(max 1 (Array.length model.explore_events)) +.
      float_of_int compact_bits/.float_of_int(max 1 (List.length model.vars)) in
    let priority (_,ctx,certificate) =
      let gain=Option.value ~default:(structural_gain ctx certificate) certificate.application_gain in
      let estimate=0.05+.0.01*.float_of_int certificate.complexity in
      let estimate=if ctx.counters=[] || can_factor then estimate else estimate*.2. in
      let cost=Option.value ~default:estimate certificate.application_cost in
      gain/.max 0.001 cost in
    let compact_pending=ref [] in
    let existing_encoding range =
      List.find_map(fun(key,_,_,encoding)->if key=range then Some encoding else None)!compact_pending in
    let current_encoding encoding={encoding with original_patterns=encoding.local_patterns} in
    let finish_pending range =
      if Option.is_some(existing_encoding range) then begin
        compact_pending:=List.filter(fun(key,_,_,_)->key<>range)!compact_pending;
        decr compact_pending_count
      end in
    let install_checkpoint previous next =
      match previous,next with
      | Packed _,Factored _->
        let vars= !variables and decoders= !restore and encoders= !translate
        and pending= !compact_pending and blocks= !populations and decoding= !decoding_supports
        and next_variable= !next_population_variable in
        let metrics=List.map(fun counter->counter,!counter)
          [proved;codes;absorbing;excluded;removed;weighted;increments;saved_events;saved_nodes;
           compact_pending_count;symmetry_groups;symmetry_members;symmetry_orbits;
           partial_jobs;retained_images;population_partial_retained;persistent_groups;population_saved_bits] in
        rollback:=(fun()->
          root:=previous;variables:=vars;restore:=decoders;translate:=encoders;
          populations:=blocks;decoding_supports:=decoding;next_population_variable:=next_variable;
          compact_pending:=pending;
          List.iter(fun(counter,value)->counter:=value)metrics)
      | _->() in
    let install_encoding ctx encoding =
      Option.iter(fun(decode,encode)->
        restore:=decode::!restore;translate:=encode::!translate;
        decoding_supports:=(ctx.private_support,decode)::!decoding_supports;
        removed:= !removed+VarsSet.cardinal ctx.private_support-List.length encoding.target_vars;
        variables:=VarsSet.union (VarsSet.diff !variables ctx.private_support)
          (VarsSet.from_list encoding.target_vars))encoding.recoding in
    let install_root range next =
      install_checkpoint !root next;
      root:=next;
      match next with
      | Factored slices->
        factored_ranges:=range::!factored_ranges;
        peak_slices:=max !peak_slices (List.length slices);true
      | Packed _->false in
    let commit_full ctx certificate factored cases =
      incr proved;codes:= !codes+Array.length certificate.patterns;
      absorbing:= !absorbing+certificate.terminal;excluded:= !excluded+certificate.pruned;
      saved_events:= !saved_events+List.length ctx.events;
      if factored then incr slice_applications;
      if ctx.counters<>[] then begin incr weighted;increments:= !increments+cases end in
    let report_gain ctx certificate encoding previous next factored elapsed =
      let compact_bits=match encoding.recoding with
        | None->0 | Some _->VarsSet.cardinal ctx.private_support-List.length encoding.target_vars in
      let gain=float_of_int(List.length ctx.events)/.float_of_int(max 1 (Array.length model.explore_events)) +.
        float_of_int compact_bits/.float_of_int(max 1 (List.length model.vars)) in
      let measure_started=Unix.gettimeofday() in
      let previous_nodes=match !current_nodes with Some _ as n->n | None->measure_nodes (diagrams previous) in
      let next_nodes=measure_nodes (diagrams next) in
      current_nodes:=next_nodes;
      let node_gain=match previous,next,previous_nodes,next_nodes with
        | Packed _,Packed _,Some before,Some after
        | Factored _,Factored _,Some before,Some after->
          incr measured_applications;
          let difference=max 0 (before-after) in
          saved_nodes:= !saved_nodes+difference;
          float_of_int difference/.float_of_int(max 1 before)
        | _->0. in
      let sampling=Unix.gettimeofday()-.measure_started in
      application_seconds:= !application_seconds+.sampling;seconds:= !seconds+.sampling;
      let cost=max 0.001 (elapsed+.sampling) in
      certificate.application_cost<-Some cost;
      certificate.application_gain<-Some(gain+.node_gain);
      renew_budget (`Application ((gain+.node_gain)/.cost,factored));
      on_round model.metrics.rounds in
    let apply_certificate ?(revalidate=false) ~retry run range ctx certificate =
      let started=Unix.gettimeofday() in
      let already_compact=existing_encoding range in
      let prepared=ref None and job=ref None and attempted=ref false and invalid=ref false in
      let work ~check =
        try
          let ctx,certificate,encoding,input=match !prepared with
            | Some prepared->prepared
            | None->
              let ctx,certificate=if ctx.independent && not revalidate then ctx,certificate else begin
                incr revalidated;
                let seed=project_seed ~check ctx.support in
                if equals seed ctx.seed then ctx,certificate
                else begin incr reproved;let ctx={ctx with seed} in ctx,discover ~check ctx end
              end in
              let encoding,input=match already_compact with
                | Some encoding->current_encoding encoding,!root
                | None->
                  let encoding=make_encoding ~check ctx certificate in
                  let input=match encoding.encode_seed with
                    | None-> !root | Some encode->map_root ~check encode !root in
                  encoding,input in
              let value=ctx,certificate,encoding,input in
              prepared:=Some value;value in
          let current=match !job with
            | Some job->job
            | None->
              let groups=compile_groups ~check encoding certificate.closures in
              let current=start_job ~check ~factor:true ~counters:ctx.counters
                ~mask:encoding.local_mask ~groups input in
              job:=Some current;current in
          current.advance ~check
        with Inconclusive->invalid:=true in
      let attempt ~retry run =
        let entered=ref false in
        let finished=run(fun ~check->
          entered:=true;attempted:=true;incr application_attempts;
          if retry then incr application_retries;
          if retry && Option.fold ~none:false ~some:(fun current->current.committed ()>0)!job then
            incr resumed_jobs;
          if ctx.counters<>[] then incr weighted_attempts;
          work ~check) in
        if not finished then begin
          if !entered then incr application_expired else incr application_skipped
        end;
        finished in
      let finished=attempt ~retry run in
      (* Resume immediately against the same immutable source. Other
         components must not advance before this suspended job resumes. *)
      let finished=match finished,!job,retry_application_budget with
        | false,Some current,Some resume when not retry && not !invalid &&
            current.committed ()>0 && not(current.finished ())->
          attempt ~retry:true resume
        | _->finished in
      let elapsed=Unix.gettimeofday()-.started in
      application_seconds:= !application_seconds+.elapsed;seconds:= !seconds+.elapsed;
      match !prepared,!job with
      | Some(ctx,certificate,encoding,_),Some current when not !invalid && current.finished ()->
        let previous= !root in
        let next=current.partial () in
        let factored=install_root range next in
        if Option.is_none already_compact then install_encoding ctx encoding else finish_pending range;
        commit_full ctx certificate factored current.increment_cases;
        let gain_encoding=if Option.is_some already_compact then {encoding with recoding=None} else encoding in
        report_gain ctx certificate gain_encoding previous next factored elapsed;
        `Applied
      | Some(ctx,certificate,encoding,input),current
          when not !invalid && (Option.is_some encoding.recoding ||
            Option.fold ~none:false ~some:(fun job->job.committed ()>0)current)->
        let next=Option.fold ~none:input ~some:(fun job->job.partial ())current in
        ignore(install_root range next);
        if Option.is_none already_compact then install_encoding ctx encoding;
        current_nodes:=None;
        incr partial_jobs;
        retained_images:= !retained_images+Option.fold ~none:0 ~some:(fun job->job.committed ())current;
        (match encoding.recoding with
        | Some _->if Option.is_none already_compact then begin
            compact_pending:=(range,ctx,certificate,encoding)::!compact_pending;
            incr compact_pending_count
          end
        | None->remaining:=range::!remaining);
        `Retained
      | _ when Option.is_some already_compact->
        if !invalid then incr application_inconclusive;
        `Retained
      | _->
        if !invalid || finished then begin incr application_inconclusive;`Failed end
        else begin
          if !attempted then
            certificate.application_cost<-Some(max (Option.value ~default:0. certificate.application_cost) (1.5*.elapsed));
          `Deferred
        end in
    let process (range,ctx,certificate) =
      match apply_certificate ~retry:false application_budget range ctx certificate with
      | `Applied->()
      | `Retained when Option.is_some retry_application_budget && Option.is_some(existing_encoding range)->
        deferred:=(range,ctx,certificate)::!deferred
      | `Retained->()
      | `Deferred when Option.is_some retry_application_budget->
        deferred:=(range,ctx,certificate)::!deferred
      | `Deferred | `Failed->remaining:=range::!remaining in
    let rec discover_component ~force_dependent (first,past,events,support)=
      check();
      let started=Unix.gettimeofday() in
      let candidate=ref None in
      let finished=budget(fun ~check->
        incr attempted;
        try candidate:=Some(prove ~check ~force_dependent (first,past) events support) with Inconclusive->()) in
      let elapsed=Unix.gettimeofday()-.started in
      proof_seconds:= !proof_seconds+.elapsed;seconds:= !seconds+.elapsed;
      (match if finished then !candidate else None with
        | None->
          (match Hashtbl.find_opt fallback_members (first,past) with
          | Some members->List.iter(discover_component ~force_dependent:true)members
          | None->remaining:=(first,past)::!remaining)
        | Some(ctx,certificate,hit)->
          incr discovered;
          if hit then incr reused else incr rebuilt;
          if ctx.counters<>[] then incr weighted_certificates;
          renew_budget `Proof;
          register_symmetry (first,past) ctx certificate;
          candidates:=((first,past),ctx,certificate)::!candidates);
      let key=shape events support in
      let pending=Hashtbl.find shapes key-1 in
      Hashtbl.replace shapes key pending;
      if pending=0 then Hashtbl.remove cache key;
      on_auxiliary "proofs" (details ()) in
    List.iter(discover_component ~force_dependent:false)ordered;
    Hashtbl.clear cache;
    (* Discover every candidate before application spends any of the shared
       credit. For overlapping writable supports, the projected entry set
       is checked again (and the certificate rebuilt if it has changed).
       Rank the remaining certificates using costs measured on their peers. *)
    (* Equal normalized certificates give a certified local symmetry.
       For a population of private components, quotient each incoming
       marking by the histogram of its local entry codes. Extract fibres
       through shared residual diagrams and certify their full orbits using
       exact cardinalities before closing them. When histogram coordinates
       are retained, the final counts use their multinomial weights. *)
    let population_memory=lazy(Property_schedule.memory_reader ()) in
    let population_memory_limit=Config.memory_bytes model.config.memory / 4 * 3 in
    let start_population ~check members =
      let checking=ref check and memory_countdown=ref 0 in
      let stop_memory ()=incr population_memory_stops;raise Population_memory in
      let memory_headroom ()=
        let resident=(Lazy.force population_memory) () in
        let heap=(Gc.quick_stat ()).heap_words*(Sys.word_size/8) in
        let free=population_memory_limit-max resident heap in
        if free<=0 then stop_memory ();
        free in
      let check ()=
        !checking ();
        decr memory_countdown;
        if !memory_countdown<=0 then begin
          ignore(memory_headroom ());memory_countdown:=1024
        end in
      check();
      let members=Array.of_list members in
      let _,first,certificate=members.(0) in
      let counters=first.counters in
      let size=Array.length members and kinds=Array.length certificate.patterns in
      (* The old limits are initial capacities, not rejection thresholds.
         Reserve room for the rest of the solver and account for the keys,
         lists and root references as well as the process's actual memory. *)
      let table_limit=ref 4096 and memo_limit=ref 4096 and roots_limit=ref 16384 in
      let entry_bytes=128+16*kinds+16*List.length counters in
      let ensure_capacity limit needed =
        if needed> !limit then begin
          check();
          let extra=min (max !limit (needed- !limit)) (memory_headroom ()/entry_bytes) in
          if extra<needed- !limit then stop_memory ();
          limit:= !limit+extra;incr population_capacity_growths
        end in
      let memo_roots=ref 0 in
      let reserve_roots count =
        ensure_capacity roots_limit (!memo_roots+count);
        memo_roots:= !memo_roots+count;
        population_memo_roots_peak:=max !population_memo_roots_peak !memo_roots in
      let encodings=Array.map(fun(range,ctx,certificate)->
        match existing_encoding range with Some encoding->current_encoding encoding
        | None->make_encoding ~check ctx certificate)members in
      let supports=Array.mapi(fun i (range,ctx,_)->
        if Option.is_some(existing_encoding range) then encodings.(i).local_mask else ctx.support)members in
      let support=Array.fold_left VarsSet.union VarsSet.empty supports in
      let width=Z.numbits(Z.of_int size) in
      let needed=width*kinds in
      let labelled=Array.fold_left(fun n encoding->n+VarsSet.cardinal encoding.local_mask)0 encodings in
      let block=if not persistent_population || needed>=labelled ||
        !next_population_variable+needed>variable_limit then None else
        let first= !next_population_variable in
        let histogram=Array.init kinds(fun code->List.init width(fun bit->first+code*width+bit)) in
        let population_members=Array.to_list(Array.mapi(fun i (_,ctx,_)->
          {member_original=ctx.private_support;member_encoded=encodings.(i).local_mask;
           member_patterns=encodings.(i).local_patterns})members) in
        Some {population_id=first;histogram;population_members;
          histogram_mask=VarsSet.from_list(Array.to_list histogram |> List.concat)} in
      let zero=List.map(fun _->Z.zero)counters in
      let entries=Array.make kinds None in
      List.iter(fun(reachable,codes)->List.iter(fun code->entries.(code)<-Some reachable)codes)certificate.closures;
      let entry_codes=List.init kinds Fun.id |> List.filter(fun code->Option.is_some entries.(code)) in
      let add table key diagram =
        let previous=Hashtbl.find_opt table key in
        if Option.is_none previous then begin
          let needed=Hashtbl.length table+1 in
          ensure_capacity table_limit needed;
          population_table_peak:=max !population_table_peak needed
        end;
        Hashtbl.replace table key (Option.value ~default:f previous ||| diagram) in
      let target_memo=Hashtbl.create 32 in
      let targets index codes =
        match Hashtbl.find_opt target_memo (index,codes) with
        | Some targets->targets
        | None->
          let table=Hashtbl.create 8 in
          List.iter(fun code->check();
            List.iter(fun(target,delta)->check();add table delta encodings.(index).local_patterns.(target))
              (Option.get entries.(code)))codes;
          let targets=Hashtbl.to_seq table |> List.of_seq in
          ensure_capacity memo_limit (Hashtbl.length target_memo+1);
          reserve_roots (List.length targets);
          Hashtbl.add target_memo (index,codes) targets;
          targets in
      let convolve table left right =
        List.iter(fun(delta,a)->List.iter(fun(change,b)->
          check();
          let sum=List.map2 Z.add delta change in
          if List.exists2(fun c d->Z.gt d c.cap)counters sum then raise Inconclusive;
          add table sum (a &&& b))right)left in
      let histogram_zero=match block with None->t | Some block->
        all(Array.to_list(Array.map(fun bits->histogram_value bits 0)block.histogram)) in
      let histogram_step block table previous codes =
        let options=List.concat_map(fun code->Option.get entries.(code))codes |> List.sort_uniq compare in
        List.iter(fun(delta,root)->List.iter(fun(code,change)->
          check();
          let sum=List.map2 Z.add delta change in
          if List.exists2(fun c d->Z.gt d c.cap)counters sum then raise Inconclusive;
          let next=shift_bits ~check block.histogram.(code) (Z.of_int size) Z.one root in
          add table sum next)options)previous in
      let increment_cases=ref 0 and orbits=ref 0 in
      let closure_memo=Hashtbl.create 32 and product_memo=Hashtbl.create 8 in
      let bounded_memo ~weight memo key compute=
        match Hashtbl.find_opt memo key with
        | Some result->result
        | None->
          check();
          let result=compute () in
          ensure_capacity memo_limit (Hashtbl.length memo+1);
          reserve_roots (weight result);
          Hashtbl.add memo key result;result in
      let choices counts=List.filter_map(fun(code,n)->if n>0 then
        Some(code,List.mapi(fun i count->if i=code then count-1 else count)counts)
        else None)(List.mapi(fun i n->i,n)counts) in
      (* Eliminate each labelled component once per distinct residual BDD.
         Equal histograms merge their outside fibres directly, without
         constructing the labelled permutations of an orbit. *)
      let module Residual=Hashtbl.Make(struct
        type t=int * B.t
        let equal (i,a)(j,b)=i=j && B.equals a b
        let hash=Hashtbl.hash
      end) in
      let residuals=Residual.create 32 in
      let zero_counts=List.init kinds (fun _->0) in
      let entry_patterns=Array.map(fun encoding->
        Array.of_list(List.map(Array.get encoding.original_patterns)entry_codes))encodings in
      let rec histogram_fibres index diagram =
        check();
        if equals diagram f then [] else
        if index=size then [zero_counts,diagram] else
        match Residual.find_opt residuals (index,diagram) with
        | Some fibres->fibres
        | None->
          let projected=and_exists_many supports.(index) diagram entry_patterns.(index) in
          let table=Hashtbl.create 8 in
          List.iteri(fun i code->
            List.iter(fun(counts,outside)->
              check();
              let counts=List.mapi(fun k n->if k=code then n+1 else n)counts in
              add table counts outside)(histogram_fibres (index+1) projected.(i)))entry_codes;
          let fibres=Hashtbl.to_seq table |> List.of_seq in
          ensure_capacity memo_limit (Residual.length residuals+1);
          reserve_roots (1+List.length fibres);
          Residual.add residuals (index,diagram) fibres;fibres in
      let factorials=Array.make (size+1) Z.one in
      for n=1 to size do factorials.(n)<-Z.mul factorials.(n-1) (Z.of_int n) done;
      let multiplicity counts=Z.divexact factorials.(size)
        (List.fold_left(fun product n->Z.mul product factorials.(n))Z.one counts) in
      let rec close_population counts=bounded_memo ~weight:List.length closure_memo counts (fun()->
        let left=List.fold_left (+)0 counts in
        if left=0 then [zero,histogram_zero] else
        let index=size-left in
        let table=Hashtbl.create 8 in
        (match block with
         | None->List.iter(fun(code,rest)->convolve table (targets index [code]) (close_population rest))(choices counts)
         | Some block->
           (* A histogram has no labelled order. Processing one entry type
              at a time avoids branching over permutations of the input. *)
           let code,rest=List.hd(choices counts) in
           histogram_step block table (close_population rest) [code]);
        Hashtbl.to_seq table |> List.of_seq) in
      let rec close_product codes n=bounded_memo ~weight:List.length product_memo (codes,n) (fun()->
        if n=0 then [zero,histogram_zero] else
        let previous=close_product codes (n-1) in
        let table=Hashtbl.create 8 in
        (match block with None->convolve table previous (targets (n-1) codes)
        | Some block->histogram_step block table previous codes);
        Hashtbl.to_seq table |> List.of_seq) in
      let input=match !root with
        | Packed packed when can_factor && counters<>[]->Factored(split ~check packed)
        | input->input in
      let factored,diagrams=match input with
        | Packed packed->false,[None,packed]
        | Factored slices->true,List.map(fun(values,slice)->Some values,slice)slices in
      let result=Hashtbl.create (List.length diagrams) in
      let partial_eligible=Option.is_none block && Array.for_all(fun(range,_,_)->
        Option.is_some(existing_encoding range) ||
        let index=Array.find_index(fun(r,_,_)->r=range)members |> Option.get in
        Option.is_none encodings.(index).recoding)members in
      if partial_eligible then List.iter(fun(key,diagram)->Hashtbl.add result key diagram)diagrams;
      let output key outside (delta,diagram) =
        check();
        let destination,shifted=match key with
          | None->None,List.fold_left2(fun root c amount->shift ~check c amount root)outside counters delta
          | Some values->
            let changes=List.combine counters delta in
            let delta=List.map(fun counter->
              match List.find_opt(fun(c,_)->c.place=counter.place)changes with
              | Some(_,d)->d | None->Z.zero)additive in
            let values=List.map2 Z.add values delta in
            if List.exists2(fun c value->Z.gt value c.cap)additive values then raise Inconclusive;
            Some values,outside in
        add result destination (shifted &&& diagram);
        incr increment_cases in
      let codes_of index diagram =
        let codes=List.filter(fun code->intersects diagram encodings.(index).original_patterns.(code))entry_codes in
        if not(equals diagram (any(List.map(Array.get encodings.(index).original_patterns)codes))) then
          raise Inconclusive;
        codes in
      (* Projection by histogram is an overapproximation only if some
         labelled permutations are absent. The marginal checks establish
         coverage by valid local codes. Equality of exact cardinalities then
         certifies that every projected outside fibre contains its full orbit.
         Neither the check nor extraction needs a labelled orbit BDD. *)
      let unclassified=ref diagrams and pending=ref [] and outputs=ref [] in
      let outside_vars=VarsSet.elements(VarsSet.diff !variables support) in
      let input_vars=VarsSet.elements !variables in
      let count root vars=check();Z.of_string(count_exact vars root) in
      let seen_histograms=Hashtbl.create 32 in
      let rec advance () =
        check();
        match !outputs with
        | (key,outside,target)::rest->output key outside target;outputs:=rest;advance ()
        | []->
          match !pending with
          | (key,counts,outside)::rest->
            let targets=close_population counts in
            if Hashtbl.mem seen_histograms counts then incr shared_orbits
            else begin Hashtbl.add seen_histograms counts ();incr orbits end;
            outputs:=List.map(fun target->key,outside,target)targets;
            pending:=rest;advance ()
          | []->match !unclassified with
            | []->()
            | (key,diagram)::rest->
              let outside=remove_variables support diagram in
              let projection=remove_variables (VarsSet.diff !variables support) diagram in
              let projections=Array.map(fun support_i->remove_variables (VarsSet.diff support support_i)projection)supports in
              let codes=Array.mapi codes_of projections in
              if Array.for_all(fun other->other=codes.(0))codes &&
                 equals diagram (Array.fold_left (&&&) outside projections) then begin
                let targets=close_product codes.(0) size in
                outputs:=List.map(fun target->key,outside,target)targets
              end else begin
                let fibres=histogram_fibres 0 diagram in
                (* Each valid input belongs to exactly one histogram. Its
                   reconstructed full orbit contains the input, so equal
                   cardinalities prove equality, including outside correlations. *)
                let labelled=List.fold_left(fun total (counts,outside)->
                  Z.add total (Z.mul (multiplicity counts) (count outside outside_vars)))Z.zero fibres in
                if not(Z.equal labelled (count diagram input_vars)) then begin
                  incr symmetry_incomplete_orbits;raise Inconclusive
                end;
                pending:=List.map(fun(counts,outside)->key,counts,outside)fibres
              end;
              unclassified:=rest;advance () in
      let population_result ()=if factored then Factored(Hashtbl.to_seq result |> Seq.filter_map(fun(key,diagram)->
        Option.map(fun values->values,diagram)key) |> List.of_seq |> List.sort(fun(a,_)(b,_)->compare a b))
        else Packed(Option.value ~default:f (Hashtbl.find_opt result None)) in
      {population_advance=(fun ~check:new_check->checking:=new_check;advance ());
       population_finished=(fun()-> !unclassified=[] && !outputs=[] && !pending=[]);
       population_result;population_encodings=encodings;population_block=block;
       population_partial=partial_eligible;population_cases=(fun()-> !increment_cases);
       population_orbits=(fun()-> !orbits);
       population_progress=(fun()-> !memo_roots+ !increment_cases+ !orbits+List.length diagrams-List.length !unclassified)} in
    let population_eligible (_,ctx,_) =
      ctx.independent && VarsSet.equal ctx.support ctx.private_support in
    let same_population ((_,ctx,certificate) as candidate) ((_,peer,other) as member) =
      certificate.class_id=other.class_id && population_eligible candidate && population_eligible member &&
      List.map(fun c->c.place)ctx.counters=List.map(fun c->c.place)peer.counters in
    let try_population members =
      let started=Unix.gettimeofday() in
      let job=ref None and attempted=ref false and invalid=ref false in
      let memory_blocked=ref false in
      let attempt () =
        let entered=ref false in
        let finished=population_budget(fun ~check->
          entered:=true;attempted:=true;incr symmetry_attempts;
          try
            let current=match !job with
              | Some current->incr population_resumes;current
              | None->let current=start_population ~check members in job:=Some current;current in
            current.population_advance ~check
          with
          | Inconclusive->invalid:=true
          | Population_memory->invalid:=true;memory_blocked:=true;job:=None
          | Out_of_memory | Status.Error(Status.Out_of_memory,_)->
            incr population_memory_stops;
            invalid:=true;memory_blocked:=true;job:=None) in
        if !entered && not finished then incr symmetry_expired;
        finished,!entered in
      let rec resume previous first =
        let finished,entered=attempt () in
        match finished,entered,!job with
        | false,true,Some current when not !invalid && not(current.population_finished ())->
          let progress=current.population_progress () in
          if first || progress>previous then resume progress false else false
        | _->finished in
      let finished=resume 0 true in
      let elapsed=Unix.gettimeofday()-.started in
      application_seconds:= !application_seconds+.elapsed;seconds:= !seconds+.elapsed;
      match !job with
      | Some current when not !invalid && current.population_finished ()->
        let next=current.population_result () and encodings=current.population_encodings in
        install_checkpoint !root next;
        root:=next;current_nodes:=None;
        let factored=match next with Factored slices->peak_slices:=max !peak_slices (List.length slices);true | _->false in
        let gain=ref 0. in
        List.iteri(fun index (range,ctx,certificate)->
          let encoding=encodings.(index) in
          if factored then factored_ranges:=range::!factored_ranges;
          let precompacted=Option.is_some(existing_encoding range) in
          if precompacted then finish_pending range else install_encoding ctx encoding;
          commit_full ctx certificate factored 0;
          let saving=match encoding.recoding with None->0 | Some _ when precompacted->0 | Some _->
            VarsSet.cardinal ctx.private_support-List.length encoding.target_vars in
          gain:= !gain+.float_of_int(List.length ctx.events)/.float_of_int(max 1 (Array.length model.explore_events)) +.
            float_of_int saving/.float_of_int(max 1 (List.length model.vars));
          certificate.application_cost<-Some(elapsed/.float_of_int(List.length members)))members;
        Option.iter(fun block->
          let labelled=List.fold_left(fun mask member->VarsSet.union mask member.member_encoded)
            VarsSet.empty block.population_members in
          let saving=VarsSet.cardinal labelled-VarsSet.cardinal block.histogram_mask in
          variables:=VarsSet.union (VarsSet.diff !variables labelled)block.histogram_mask;
          populations:=block::!populations;
          next_population_variable:=block.population_id+VarsSet.cardinal block.histogram_mask;
          incr persistent_groups;population_saved_bits:= !population_saved_bits+saving;
          removed:= !removed+saving;
          gain:= !gain+.float_of_int saving/.float_of_int(max 1 (List.length model.vars)))current.population_block;
        incr symmetry_groups;symmetry_members:= !symmetry_members+List.length members;
        symmetry_orbits:= !symmetry_orbits+current.population_orbits ();
        if List.exists(fun(_,ctx,_)->ctx.counters<>[])members then increments:= !increments+current.population_cases ();
        renew_budget (`Population (!gain/.max 0.001 elapsed,factored,List.length members));
        on_round model.metrics.rounds;`Applied
      | Some current when current.population_partial && current.population_cases ()>0->
        (* The partial images are reachable and include the input, but they
           do not certify a closed population. Prefer the smaller seed for
           the transitive certificates, and always return every member to
           the application pass. An enlarged labelled seed can be much more
           expensive to close than the original one. *)
        incr population_partial_fallbacks;
        population_retry_certificates:= !population_retry_certificates+List.length members;
        if finished || !invalid then incr symmetry_inconclusive;
        let previous= !root and next=current.population_result () in
        let measure_started=Unix.gettimeofday() in
        let before=match !current_nodes with Some _ as n->n | None->measure_nodes (diagrams previous) in
        let after=match before with Some _->measure_nodes (diagrams next) | None->None in
        let sampling=Unix.gettimeofday()-.measure_started in
        application_seconds:= !application_seconds+.sampling;seconds:= !seconds+.sampling;
        (match before,after with
         | Some before,Some after when after<before->
           install_checkpoint previous next;root:=next;current_nodes:=Some after;
           List.iter(fun(range,_,_)->
             match next with Factored _->factored_ranges:=range::!factored_ranges | _->())members;
           incr partial_jobs;incr population_partial_retained;
           retained_images:= !retained_images+current.population_cases ()
         | _->());
        `Partial
      | _ when !memory_blocked->incr symmetry_inconclusive;`Skipped
      | _->if !attempted then begin
          if finished || !invalid then incr symmetry_inconclusive;
          `Failed
        end else `Skipped in
    let by_priority a b=Float.compare (priority b) (priority a) in
    let rec close_population_group members =
      check();
      let size=List.length members in
      if size<3 then members else
      match try_population members with
      | `Applied->[]
      | `Skipped | `Partial->members
      | `Failed when size>=6->
        incr symmetry_splits;
        let half=size/2 in
        let first=close_population_group (List.take half members) in
        first@close_population_group (List.drop half members)
      | `Failed->members in
    let rec population_pass = function
      | []->[]
      | candidate::rest->
        let peers,others=List.partition(same_population candidate)rest in
        let unresolved=close_population_group (candidate::peers) in
        on_auxiliary "population" (details ());
        unresolved@population_pass others in
    let rec apply_candidates candidates =
      match List.stable_sort by_priority candidates with
      | []->()
      | candidate::rest->
        check();process candidate;
        on_auxiliary "applications" (details ());
        apply_candidates rest in
    let proven_candidates=List.rev !candidates in
    (* Recode independent entry sets before giving any closure or population
       the opportunity to consume the shared phase credit. The retained local
       graph is also a complete fallback on the new coordinates. *)
    let try_compact ~before (range,ctx,certificate) =
      check();
      if ctx.independent && Option.is_none(existing_encoding range) &&
        (VarsSet.cardinal ctx.private_support>Z.numbits(Z.of_int(Array.length certificate.patterns-1)) ||
         not(VarsSet.equal ctx.private_support ctx.support)) then begin
        let started=Unix.gettimeofday() in
        let candidate=ref None in
        let finished=compaction_budget(fun ~check->
          let encoding=make_encoding ~check ctx certificate in
          Option.iter(fun encode->
            candidate:=Some(encoding,map_root ~check encode !root))encoding.encode_seed) in
        let elapsed=Unix.gettimeofday()-.started in
        compaction_seconds:= !compaction_seconds+.elapsed;seconds:= !seconds+.elapsed;
        match finished,!candidate with
        | true,Some(encoding,next)->
          root:=next;install_encoding ctx encoding;current_nodes:=None;
          remaining:=List.filter((<>)range)!remaining;
          compact_pending:=(range,ctx,certificate,encoding)::!compact_pending;
          incr compact_pending_count;incr compact_only;
          if before then incr precompacted;
          let gain=float_of_int(VarsSet.cardinal ctx.private_support-List.length encoding.target_vars)
            /.float_of_int(max 1 (List.length model.vars)) in
          renew_budget (`Compaction (gain/.max 0.001 elapsed));
          on_compaction ();
          on_auxiliary "compact" (details ())
        | _->()
      end in
    let savings (_,ctx,certificate)=
      VarsSet.cardinal ctx.private_support-Z.numbits(Z.of_int(Array.length certificate.patterns-1)) in
    List.iter(try_compact ~before:true) (List.stable_sort(fun a b->compare(savings b)(savings a))proven_candidates);
    apply_candidates (population_pass (List.stable_sort by_priority proven_candidates));
    candidates:=[];
    (* Each deferred certificate receives at most one further attempt.
       The budget controller can reserve credit for retries even when the
       first pass has not completed a certificate yet. *)
    Option.iter(fun run->
      let retries=List.rev !deferred in
      let rec retry_candidates candidates =
        match List.stable_sort by_priority candidates with
        | []->()
        | (range,ctx,certificate)::rest->
          check();
          (match apply_certificate ~retry:true run range ctx certificate with
           | `Applied->remaining:=List.filter((<>)range)!remaining
           | `Retained->()
           | `Deferred | `Failed->remaining:=range::!remaining);
          on_auxiliary "retries" (details ());
          retry_candidates rest in
      retry_candidates retries)retry_application_budget;
    deferred:=[];
    (* Reconstruct the binary counter coordinates once, within the reserved
       credit. If this exceeds the budget, retain the last packed checkpoint
       and let ordinary closure handle all components applied after it. *)
    let finish_materialization () =
      let packed=match !root with
      | Packed packed->packed
      | Factored _->
        on_auxiliary "materialize" (details ());
        let started=Unix.gettimeofday() in
        let result=ref None in
        let finished=materialization_budget(fun ~check->result:=Some(materialize ~check !root)) in
          let elapsed=Unix.gettimeofday()-.started in
          materialization_seconds:= !materialization_seconds+.elapsed;
          seconds:= !seconds+.elapsed;
        match finished,!result with
        | true,Some packed->packed
        | _->
          rolled_back:=List.length !factored_ranges;
          let affected= !factored_ranges in
          !rollback();
          remaining:=List.filter(fun range->not(List.exists(fun(r,_,_,_)->r=range)!compact_pending))
            (affected@ !remaining);
          materialize ~check !root in
      rollback:=(fun()->());factored_ranges:=[];
      root:=Packed packed in
    finish_materialization ();
    List.iter(fun((range,_,_) as candidate)->
      if List.mem range !remaining then try_compact ~before:false candidate)proven_candidates;
    (* Compaction is a certificate-backed change of coordinates, independent
       of the shortcut budget. Run the exact local graph on compact codes
       for unfinished components, before ordinary closure of the rest. *)
    let rec close_pending ()=match !compact_pending with
      | []->()
      | (_,ctx,certificate,encoding)::rest->
      check();on_auxiliary "compact_fallback" (details ());
      let started=Unix.gettimeofday() in
      let edges=Array.to_list(Array.mapi(fun code targets->targets,[code])certificate.edges) in
      let groups=compile_groups ~check encoding edges in
      let rec close ()=
        let previous= !root in
        let job=start_job ~check ~factor:true ~counters:ctx.counters
          ~mask:encoding.local_mask ~groups previous in
        job.advance ~check;
        let next=job.partial () in
        root:=next;
        incr compact_fallback_rounds;
        model.metrics.rounds<-model.metrics.rounds+1;
        on_round model.metrics.rounds;
        if not(roots_equal previous next) then close () in
      close();incr compact_fallback_closed;decr compact_pending_count;
      let gain=float_of_int(List.length ctx.events)/.float_of_int(max 1 (Array.length model.explore_events)) in
      on_compact_closure (gain/.max 0.001 (Unix.gettimeofday()-.started));
      compact_pending:=rest;close_pending () in
    compact_pending:=List.rev !compact_pending;
    let close_compacted ()=try close_pending () with Inconclusive->
      (* Restore the original coordinates if a local graph cannot be used
         on the current symbolic root. All committed partial images remain
         reachable and the ordinary closure handles the unresolved ranges. *)
      let packed=materialize ~check !root in
      let labelled=expand_populations ~check !populations packed in
      root:=Packed(List.fold_left(fun root decode->decode root)labelled !restore);
      variables:=active;restore:=[];translate:=[];populations:=[];decoding_supports:=[];removed:=0;
      remaining:=List.map(fun(range,_,_,_)->range)!compact_pending@ !remaining;
      compact_pending:=[];compact_pending_count:=0 in
    close_compacted ();
    (* A successful fallback closure is useful progress in its own right.
       Spend the renewed credit on still-unapplied certificates before
       giving the entire remaining problem to ordinary exploration. *)
    if !compact_fallback_closed>0 && !remaining<>[] then begin
      root:=Packed(materialize ~check !root);
      let retry=Option.value ~default:application_budget retry_application_budget in
      let candidates=List.filter(fun(range,_,_)->List.mem range !remaining)proven_candidates in
      List.iter(fun(range,ctx,certificate)->
        check();
        let before= !application_attempts in
        let result=apply_certificate ~revalidate:true ~retry:true retry range ctx certificate in
        post_compact_attempts:= !post_compact_attempts+(!application_attempts-before);
        (match result with
        | `Applied->remaining:=List.filter((<>)range)!remaining
        | `Retained->
          if Option.is_some(existing_encoding range) then remaining:=List.filter((<>)range)!remaining
        | `Deferred | `Failed->());
        on_auxiliary "retries" (details ())) (List.stable_sort by_priority candidates);
      finish_materialization ();
      compact_pending:=List.rev !compact_pending;
      close_compacted ()
    end;
    let packed=materialize ~check !root in
    root:=Packed packed;
    let expand root=List.fold_left(fun root decode->decode root)(expand_populations ~check !populations root)!restore in
    let encode predicate=List.fold_right(fun encode root->encode root)!translate predicate in
    let result root variables expand encode blocks =
      let expanded=lazy(expand root) in
      if Array.exists(fun event->not(equals event.overflow f))model.explore_events then
        check_overflow ~check ~intersects model (Lazy.force expanded);
      let fields=details ()@["phase_compact_variables",`Int(List.length variables)] in
      on_auxiliary "complete" fields;
      let vars=VarsSet.from_list variables in
      (* Expand only the distinguished members read by a labelled predicate.
         The remaining histogram stands for all permutations of the other
         members, so its multinomial weight uses the reduced population size. *)
      let distinguished_cache=Hashtbl.create 8 in
      let distinguish needed =
        let selection=List.map(fun block->List.map needed block.population_members)blocks in
        match Hashtbl.find_opt distinguished_cache selection with
        | Some result->result
        | None->
          let result=List.fold_left2(fun (root,vars,remaining) block flags->
            let selected,kept=List.combine flags block.population_members |> List.partition fst in
            let root,vars=List.fold_left(fun(root,vars) (_,member)->
              check();expand_member ~check block member root,VarsSet.union vars member.member_encoded)
              (root,vars)selected in
            if kept=[] then
              remove_variables block.histogram_mask root,VarsSet.diff vars block.histogram_mask,remaining
            else root,vars,{block with population_members=List.map snd kept}::remaining)
            (root,vars,[])blocks selection in
          (* Many original transition guards distinguish the same process.
             Reuse its expansion without retaining an unbounded collection
             of labelled roots. *)
          if Hashtbl.length distinguished_cache>=16 then Hashtbl.clear distinguished_cache;
          Hashtbl.add distinguished_cache selection result;result in
      let condition predicate =
        let predicate=encode predicate in
        let root,vars,remaining=distinguish(fun member->
          not(equals predicate (remove_variables member.member_encoded predicate))) in
        root,vars,remaining,predicate in
      let count_states ()=weighted_count ~check blocks vars root in
      let count_where predicate =
        let root,vars,blocks,predicate=condition predicate in
        weighted_count ~check blocks vars (root &&& predicate) in
      let intersects_where predicate =
        let root,_,_,predicate=condition predicate in intersects root predicate in
      let transfer_quotient ~reads ~writes apply =
        let needed member=not(VarsSet.disjoint member.member_original writes) ||
          List.exists(fun predicate->
            not(equals predicate (remove_variables member.member_original predicate)))reads in
        if blocks=[] || List.for_all(fun block->List.for_all needed block.population_members)blocks then None
        else begin
          let root,_,remaining=distinguish needed in
          let retained=List.fold_left(fun support block->List.fold_left(fun support member->
            VarsSet.union support member.member_original)support block.population_members)VarsSet.empty remaining in
          let later,now=List.partition(fun(mask,_)->not(VarsSet.disjoint mask retained)) !decoding_supports in
          let decode root steps=List.fold_left(fun root (_,decode)->decode root)root steps in
          let quotient_root=apply (decode root now) in
          let quotient_key=List.map(fun block->block.population_id::
            List.map(fun member->VarsSet.min_elt member.member_original)block.population_members)remaining in
          Some {quotient_root;quotient_key;
            expand_quotient=(fun root->decode (expand_populations ~check remaining root)later)}
        end in
      {compact_root=root;compact_vars=variables;restore=(fun()->Lazy.force expanded);
        translate=encode;count_states;count_where;intersects_where;transfer_quotient;auxiliary_details=fields} in
    match !remaining with
    | [] when Option.is_some model.phase_components->
      result packed (VarsSet.elements !variables) expand encode !populations
    | _->
      let ranges=List.sort_uniq compare !remaining |> List.concat_map(fun range->
        Option.value ~default:[range] (Hashtbl.find_opt fallback_ranges range)) |> List.sort_uniq compare in
      let groups=List.map(fun(first,past)->Array.sub model.event_groups first (past-first))ranges in
      let offset=ref 0 in
      let ranges=List.map(fun groups->let first= !offset in offset:=first+Array.length groups;first,!offset)groups in
      let events=Array.concat groups |> Array.to_list |> List.concat_map Array.to_list
        |> List.concat_map(fun event->event.provenance)
        |> List.sort_uniq String.compare |> List.map(Hashtbl.find by_id) |> Array.of_list in
      (* A bound witness needs the original fields. When remaining firings
         have no overflow predicates they can close directly on the compact
         root, since their supports exclude every re-encoded field. *)
      let keep_compact=Option.is_some model.phase_components &&
        Array.for_all(fun event->equals event.overflow f)events in
      let seed,vars,expand,encode=if keep_compact then packed,VarsSet.elements !variables,expand,encode
        else expand packed,model.vars,Fun.id,Fun.id in
      let pending=match model.phase_components with None->model | Some _->
        {model with initial=seed;vars;phase_components=Some ranges;event_groups=Array.concat groups;
          explore_events=events} in
      on_auxiliary "fallback" (details ()@["phase_compact_variables",`Int(List.length vars)]);
      let reached=explore ~check ~intersects ~on_round pending in
      result reached vars expand encode (if keep_compact then !populations else [])

  let token_value model i n =
    let bits=token_bits model i in
    if Z.sign n<0 || Z.numbits n>Array.length bits then f else
    all(Array.to_list(Array.mapi(fun b bit->if Z.testbit n b then bit else not' bit)bits))
  let marking model marking=
    domain model &&& all(Array.to_list(Array.mapi(token_value model)marking))
  let with_initial model initial = { model with initial=initial &&& domain model }
  let witness ?(check=(fun()->())) ?(allow_incomplete=false) model ~reached ~target =
    let exception Missing_path in
    if equals target f then None else try
      let pick set =
        let exception Found of Z.t array in
        try iter(fun bindings->raise(Found(decode model(fun v->List.assoc v bindings)))) model.vars set;
          Status.fail Internal_error "empty witness layer"
        with Found marking->marking in
      let layers=ref[target] and frontier=ref target and seen=ref target in
      while equals f (!frontier &&& model.initial) do
        check();let next=pre ~check model !frontier &&& reached &&& not' !seen in
        if equals next f then begin
          if allow_incomplete then raise Missing_path;
          Status.fail Internal_error "target has no reachable witness"
        end;
        seen:= !seen ||| next;frontier:=next;layers:=next::!layers
      done;
      let first=pick (!frontier &&& model.initial) in
      let current=ref first and trace=ref [] and markings=ref[first] in
      List.iter(fun layer->
        check();let source=marking model !current in
        let event=Array.find_opt(fun event->not(equals f (image model event source &&& layer)))model.events in
        let event=match event with Some e->e | None->Status.fail Internal_error "broken witness layer" in
        let next=pick(image model event source &&& layer) in
        let exact=Petri.fire (Petri.transition model.net event.id) !current in
        if exact<>next then Status.fail Internal_error "witness firing mismatch";
        current:=next;trace:=event.id::!trace;markings:=next::!markings
      )(List.tl !layers);
      Some(List.rev !trace,List.rev !markings)
    with Missing_path->None

  let bits_le bits limit=bits_le bits limit
  let add_bits width left right carry=add_bits width left right carry
  let multiply_bits width bits coefficient=multiply_bits width bits coefficient
end
