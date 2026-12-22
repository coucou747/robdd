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
  let groups,ordering=if List.mem config.order ["transition-interleaved";"transition-contiguous"] then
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
    if List.mem config.order ["transition-interleaved";"transition-contiguous"] then begin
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

