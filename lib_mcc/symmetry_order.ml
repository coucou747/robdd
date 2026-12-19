let ranks places families =
  let rank=Array.make places (-1) and next=ref 0 in
  let add place=
    if rank.(place)<0 then begin
      rank.(place)<- !next;
      incr next
    end in
  List.iter(fun family->Array.iter(Array.iter add)family.Symmetry.members)families;
  Array.iteri(fun p _->add p)rank;
  rank

let candidate net (config:Config.t) plan families =
  let rank=ranks (Array.length net.Petri.places) families in
  let by_rank places =
    Array.fold_left(fun best p->min best rank.(p)) max_int places in
  match plan with
  | Symbolic.Legacy layout->
    let baseline=Symbolic.legacy_groups layout in
    let groups=List.stable_sort(fun a b->Int.compare (by_rank a) (by_rank b))baseline in
    if groups=baseline then None else Some(Symbolic.Legacy (Symbolic.with_legacy_group_order layout groups))
  | Symbolic.Reduced(reduction,layout,timings)->
    let groups=Array.init(Array.length (Reduction.groups reduction))Fun.id in
    let priorities=Array.map(fun g->by_rank g.Reduction.places)(Reduction.groups reduction) in
    Array.stable_sort(fun a b->Int.compare priorities.(a) priorities.(b))groups;
    let baseline,positions=
      if List.mem config.order ["bit-interleaved";"transition-interleaved"] then
        Layout.bit_order layout,Transition_order.bit_interleave
          (Array.map Z.to_int layout.Layout.widths) groups
      else
        let positions=Array.to_list groups |> List.concat_map(fun g->
          List.init(Z.to_int layout.widths.(g))(fun b->g,b)) in
        (Array.to_list(Array.mapi(fun g width->List.init(Z.to_int width)(fun b->g,b))layout.widths)
         |> List.concat),positions in
    if positions=baseline then None
    else Some(Symbolic.Reduced(reduction,{layout with positions=Some positions},timings))

type measurement = { preparation_nodes : int; preparation_operations : int; reached_nodes : int }

let improves ~baseline candidate =
  candidate.preparation_operations<=baseline.preparation_operations &&
  candidate.preparation_nodes+candidate.reached_nodes <
    baseline.preparation_nodes+baseline.reached_nodes

let to_json m =
  `Assoc["preparation_nodes",`Int m.preparation_nodes;
    "preparation_operations",`Int m.preparation_operations;"sample_reached_nodes",`Int m.reached_nodes]

exception Probe_limit

let measure ~check net config plan =
  (* Use a fresh manager for each order so neither inherits the other's
     unique table or cached operations. Bound speculative compilation. *)
  let operations=ref 0 in
  let limit=Unix.gettimeofday()+.0.5 in
  let check () =
    check();
    if Unix.gettimeofday()>limit then raise Probe_limit in
  let tick () =
    incr operations;
    if !operations land 255=0 then check();
    if !operations>200_000 then raise Probe_limit in
  let module Table=Robdds.Table.Make(Symbolic.V) in
  let module B=struct
    include Table
    let asserttrue v=tick();asserttrue v
    let assertfalse v=tick();assertfalse v
    let assertvar v b=tick();assertvar v b
    let (&&&) a b=tick();a &&& b
    let (|||) a b=tick();a ||| b
    let conj xs=tick();conj xs
    let disj xs=tick();disj xs
    let equal_var a b=tick();equal_var a b
    let and_exists vs a b=tick();and_exists vs a b
    let and_exists_assign vs a b assigned=tick();and_exists_assign vs a b assigned
    let and_exists_flip vs map a b=tick();and_exists_flip vs map a b
    let remove_variables vs a=tick();remove_variables vs a
    let polarity_flip vs a=tick();polarity_flip vs a
    let rename_variables map a=tick();rename_variables map a
  end in
  let module S=Symbolic.Make(B) in
  let config={config with Config.diagnostics=false} in
  let run () =
    let model=S.Compile.compile_prepared ~check:Table.checkpoint ~and_exists_assign:B.and_exists_assign
      ~backend:Config.Table plan net config in
    let preparation_operations= !operations in
    let nodes=B.count_nodes in
    let preparation_nodes=Array.fold_left(fun count (e:S.event)->
      check();
      let count=count+nodes (S.Model.event_guard e)+nodes (S.Model.event_overflow e) in
      let count=match S.Model.event_update e with
        | S.Simple u->count+nodes u.assigned
        | S.Mixed u->count+nodes (S.Model.fixed_values u)
        | S.Local_relation _->count in
      if Symbolic.Deferred.is_val (S.Model.event_relation e) then count+nodes(Symbolic.Deferred.force (S.Model.event_relation e)) else count
    )(nodes (S.Model.initial model))(S.Model.events model) in
    let rec sample rounds reached frontier =
      check();
      if rounds=0 || B.equals frontier B.f then nodes reached else
      let next=B.(&&&) (S.Image.post model frontier) (B.not' reached) in
      sample (rounds-1) (B.(|||) reached next) next in
    {preparation_nodes;preparation_operations;reached_nodes=sample 3 (S.Model.initial model) (S.Model.initial model)} in
  Table.with_budget ~memory_used:(Property_schedule.memory_reader ()) ~memory:(Config.memory_bytes config.memory) ~check run
