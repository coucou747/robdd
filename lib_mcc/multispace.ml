type layout = {
  control : string;
  fixed : Z.t option array;
  stored : int array;
  net : Petri.t;
  binary : Symbolic.legacy_layout;
  width : int;
}

type plan = {
  a : layout;
  b : layout;
  crossing : Petri.transition;
  config : Config.t;
  transfer_variables : int;
  variables : int;
  estimate : (string * Yojson.Safe.t) list;
}

let required_variables plan = plan.variables

let diagnostics plan =
  let mode layout = `Assoc [
    "control", `String layout.control;
    "state_variables", `Int layout.width;
    "internal_transitions", `Int (Array.length layout.net.transitions);
  ] in
  ["modes", `List [mode plan.a; mode plan.b];
   "transition", `String plan.crossing.id;
   "max_local_bits", `Int (max plan.a.width plan.b.width);
   "transfer_source_bits", `Int plan.a.width;
   "transfer_target_bits", `Int plan.b.width;
   "transfer_variables", `Int plan.transfer_variables;
   "peak_work_bits", `Int plan.variables] @ plan.estimate

exception Reject of string

let control_candidates ~check (net : Petri.t) =
  (* In this fragment both control places change on exactly one transition. *)
  let occurrences = Array.make (Array.length net.places) 0 in
  Array.iter (fun (tr : Petri.transition) ->
    check ();
    List.iter (fun (i, _) -> occurrences.(i) <- occurrences.(i) + 1) tr.delta
  ) net.transitions;
  Array.to_seq net.transitions |> Seq.flat_map (fun (tr : Petri.transition) ->
    check ();
    let endpoint i initial =
      occurrences.(i) = 1 && Z.equal net.places.(i).initial initial in
    let sources = List.filter_map (fun (i, delta) ->
      if Z.equal delta Z.minus_one && endpoint i Z.one then Some i else None
    ) tr.delta in
    let targets = List.filter_map (fun (i, delta) ->
      if Z.equal delta Z.one && endpoint i Z.zero then Some i else None
    ) tr.delta in
    Seq.flat_map (fun a -> Seq.map (fun b -> a, b, tr) (List.to_seq targets))
      (List.to_seq sources))

let possible upper (tr : Petri.transition) =
  List.for_all (fun (i, pre) ->
    Option.fold ~none:true ~some:(Z.leq pre) (upper i)
  ) tr.pre

let classify ~check (net : Petri.t) upper a b (crossing : Petri.transition) =
  (* Nonnegative markings and preservation of A+B=1 give coverage and
     disjointness. Check every transition against both control markings. *)
  let control mode i =
    if i = a || i = b then Some (if i = mode then Z.one else Z.zero) else upper i in
  let inside_a = ref [] and inside_b = ref [] in
  Array.iter (fun (tr : Petri.transition) ->
    check ();
    let da = Petri.delta tr a and db = Petri.delta tr b in
    if not (Z.equal (Z.add da db) Z.zero) then raise (Reject "control_sum_not_preserved");
    let classify_from source target internals =
      if possible (control source) tr then
        let post = Z.succ (Petri.delta tr source) in
        if Z.equal post Z.one then internals := tr :: !internals
        else if not (Z.equal post Z.zero && source = a && target = b && tr.id = crossing.id) then
          raise (Reject "uncertified_mode_edge")
    in
    classify_from a b inside_a;
    classify_from b a inside_b
  ) net.transitions;
  if not (possible (control a) crossing) then raise (Reject "conversion_disabled");
  List.rev !inside_a, List.rev !inside_b

let unchanged ~check size transitions =
  let fixed = Array.make size true in
  List.iter (fun (tr : Petri.transition) ->
    check ();
    List.iter (fun (i, _) -> fixed.(i) <- false) tr.delta
  ) transitions;
  fixed

let make_layout ~check (original : Petri.t) upper control fixed initial events =
  let slots = Array.make (Array.length fixed) (-1) in
  let stored = Array.to_list (Array.mapi (fun i value ->
    if Option.is_none value then Some i else None) fixed)
    |> List.filter_map Fun.id |> Array.of_list in
  Array.iteri (fun slot place -> slots.(place) <- slot) stored;
  let bounds = Array.map (fun i ->
    match upper i with
    | Some bound -> bound
    | None -> raise (Reject "retained_place_without_certified_bound")
  ) stored in
  let project arcs = List.filter_map (fun (i, weight) ->
    if slots.(i) < 0 then None else Some (slots.(i), weight)
  ) arcs in
  let transitions = List.filter_map (fun (tr : Petri.transition) ->
    check ();
    let local_upper i = match fixed.(i) with Some _ as v -> v | None -> upper i in
    if not (possible local_upper tr) then None
    else begin
      if List.exists (fun (i, _) -> Option.is_some fixed.(i)) tr.delta then
        raise (Reject "internal_transition_changes_reconstructed_place");
      Some (Petri.Arcs.transition tr.id (project tr.pre) (project tr.post))
    end
  ) events |> Array.of_list in
  let places = Array.map (fun i -> { original.places.(i) with Petri.initial = initial i }) stored in
  let net = { Petri.places; transitions; metadata = [] } in
  let binary = Symbolic.bounded_binary bounds in
  let required = Symbolic.legacy_required binary in
  if Z.gt required Config.symbolic_variable_limit then raise (Reject "local_variable_capacity");
  { control = original.places.(control).id; fixed; stored; net; binary;
    width = Z.to_int required / 2 }

let boundary_upper ~check (source : layout) upper (crossing : Petri.transition) =
  let pre = Array.map (Petri.pre crossing) source.stored in
  let local = source.net in
  let places = Array.map (fun (p : Petri.place) ->
    Petri_reduction.Net.{ id = p.id; initial = p.initial }
  ) local.places in
  let incidence = Petri_reduction.Incidence.make { places; transitions = local.transitions } in
  let limits = Array.init (Array.length source.fixed) upper in
  (* Within A, a component whose total never increases bounds each member.
     The crossing guard commits part of that budget to its input arcs. *)
  List.iter (fun (slots, rows) ->
    check ();
    let nonincreasing = List.for_all (fun ri ->
      check ();
      Z.sign (List.fold_left (fun sum (_, d) -> Z.add sum d) Z.zero incidence.delta.(ri)) <= 0
    ) rows in
    if nonincreasing then begin
      let spare = Array.fold_left (fun total slot ->
        Z.add total (Z.sub local.places.(slot).initial pre.(slot))
      ) Z.zero slots in
      if Z.sign spare >= 0 then Array.iter (fun slot ->
        let i = source.stored.(slot) in
        let cap = Z.add spare pre.(slot) in
        limits.(i) <- Some (Option.fold ~none:cap ~some:(Z.min cap) limits.(i))
      ) slots
    end
  ) (Petri_reduction.Invariants.components incidence);
  Array.get limits

let prepare ~check (net : Petri.t) (config : Config.t) global =
  let failure reason fields = Error (`Assoc (("enabled", `Bool false) :: ("reason", `String reason) :: fields)) in
  let prepare_candidates first rest =
    let reduction = match global with
      | Symbolic.Reduced (reduction, _, _) -> reduction
      | Symbolic.Legacy _ ->
        (try Reduction.analyze ~check net config with
         | Failure _ | Status.Error (Status.Internal_error, _) ->
           raise (Reject "invariant_analysis_failed")) in
    let global_state = match global with
      | Symbolic.Reduced (_, layout, _) -> layout.Layout.state
      | Symbolic.Legacy layout -> Z.div (Symbolic.legacy_required layout) (Z.of_int 2) in
    let global_work = Symbolic.required_variables global in
    let upper i =
      if (Reduction.invariant_bounds reduction).(i) then Some (Reduction.bounds reduction).(i)
      else None in
    let known = Array.mapi (fun i value -> match value with
      | Some _ -> value
      | None when upper i = Some Z.zero -> Some Z.zero
      | None -> None
    ) (Reduction.constants reduction) in
    let global_upper i = match known.(i) with Some _ as value -> value | None -> upper i in
    let config_local = { config with reduction = "none"; encoding = "binary"; order = "transition-interleaved";
      relation = "local"; representation = "relation"; temporaries = "auto";
      strategy = "bfs-frontier"; event_groups = "size" } in
    let build (a, b, crossing) =
      let inside_a, inside_b = classify ~check net global_upper a b crossing in
      let initial = Petri.initial net in
      if not (Z.equal initial.(a) Z.one && Z.equal initial.(b) Z.zero) then
        raise (Reject "initial_control_marking");
      let fixed_a = Array.mapi (fun i stable ->
        if stable then Some initial.(i) else None
      ) (unchanged ~check (Array.length initial) inside_a) in
      let upper_a i = match fixed_a.(i) with Some _ as value -> value | None -> upper i in
      if not (possible upper_a crossing) then raise (Reject "conversion_disabled");
      let a_layout = make_layout ~check net upper a fixed_a (Array.get initial) inside_a in
      let exit_upper = boundary_upper ~check a_layout upper crossing in
      (* A retained source counter is pinned at the boundary only when its
         certified exit upper bound meets the firing guard. *)
      let entry_value i =
        let input = match fixed_a.(i), exit_upper i with
          | Some _ as value, _ -> value
          | None, Some cap when Z.equal cap (Petri.pre crossing i) -> Some cap
          | _ -> None in
        Option.map (fun v -> Z.add v (Petri.delta crossing i)) input in
      let fixed_b = Array.mapi (fun i stable ->
        if stable then entry_value i else None
      ) (unchanged ~check (Array.length initial) inside_b) in
      let a = a_layout in
      let b = make_layout ~check net upper b fixed_b (fun _ -> Z.zero) inside_b in
      let max_width = max a.width b.width in
      let transfer_variables = max (max 0 (2 * a.width - 1)) (2 * b.width) in
      let variables = 2 * max_width in
      let closure_cost width transitions =
        Z.mul (Z.mul (Z.succ width) (Z.succ width)) (Z.of_int (1 + transitions)) in
      let cost (layout : layout) =
        closure_cost (Z.of_int layout.width) (Array.length layout.net.transitions) in
      let transfer_cost = Z.of_int (1 + a.width + b.width) in
      let local_cost = Z.add (Z.add (cost a) (cost b)) transfer_cost in
      let global_cost = closure_cost global_state (Array.length net.transitions) in
      let estimate =
        ["global_state_variables", `Intlit (Z.to_string global_state);
         "global_work_variables", `Intlit (Z.to_string global_work);
         "transfer_cost_estimate", `Intlit (Z.to_string transfer_cost);
         "local_cost_estimate", `Intlit (Z.to_string local_cost);
         "global_cost_estimate", `Intlit (Z.to_string global_cost)] in
      let plan = { a; b; crossing; config = config_local; transfer_variables; variables; estimate } in
      if Z.geq (Z.of_int max_width) global_state then failure "local_layout_not_narrower" (diagnostics plan)
      else if config.multispace = "auto" &&
        (Z.gt (Z.of_int variables) global_work || Z.geq local_cost global_cost)
      then failure "estimated_cost_not_favorable" (diagnostics plan)
      else Ok plan
    in
    let evaluate ((a, b, (tr : Petri.transition)) as candidate) =
      try build candidate with Reject reason ->
        failure reason ["control_places", `List [`String net.places.(a).id; `String net.places.(b).id];
                        "transition", `String tr.id] in
    let rec select remaining first_failure candidates =
      if remaining = 0 then first_failure
      else match candidates () with
        | Seq.Nil -> first_failure
        | Seq.Cons (candidate, rest) ->
          match evaluate candidate with
          | Ok _ as result -> result
          | Error _ -> select (remaining - 1) first_failure rest in
    match evaluate first with
    | Ok _ as result -> result
    | Error _ as rejected -> select 15 rejected rest
  in
  if config.multispace = "off" then failure "disabled" []
  else if config.exam <> "StateSpace" then failure "exam_outside_scope" []
  else if config.encoding <> "binary" || config.bounds <> "certified" then
    failure "requires_binary_encoding_and_certified_bounds" []
  else match control_candidates ~check net () with
    | Seq.Nil -> failure "no_irreversible_control_pair" []
    | Seq.Cons (first, rest) ->
      try prepare_candidates first rest with Reject reason -> failure reason []

module Make (B : Robdds.Intf.S with type var = int) = struct
  module S = Symbolic.Make (B)
  open B

  type a
  type b
  type 'mode space = { layout : layout; model : S.model }
  type 'mode states = States of B.t
  type ('source, 'target) transfer = {
    relation : B.t;
    guard : B.t;
    source_vars : VarsSet.t;
    target_vars : VarsSet.t;
    write_target : int VarsMap.t;
    read_target : int VarsMap.t;
    event : string;
  }
  type solution = {
    a : a space;
    b : b space;
    reached_a : a states;
    reached_b : b states;
    conversion : (a, b) transfer;
    build_seconds : float;
    apply_seconds : float;
  }

  let compile ~check backend config (layout : layout) =
    let model = S.Compile.compile_prepared ~check ~backend (Symbolic.Legacy layout.binary) layout.net config in
    { layout; model }

  let compile_transfer ~check (source : 'source space) (target : 'target space)
      (tr : Petri.transition) : ('source, 'target) transfer =
    let source_vars = S.Model.vars source.model and target_vars = S.Model.vars target.model in
    (* Current bits are even in both layouts. The destination occupies the
       odd bits during conversion, including where the layouts overlap. *)
    let write_target = VarsMap.from_list (List.map (fun v -> v, v + 1) target_vars)
    and read_target = VarsMap.from_list (List.map (fun v -> v + 1, v) target_vars) in
    let source_slots = Array.make (Array.length source.layout.fixed) (-1) in
    Array.iteri (fun slot i -> source_slots.(i) <- slot) source.layout.stored;
    let bits i = match source.layout.fixed.(i) with
      | Some v -> S.Arithmetic.constant_bits (Z.numbits v) v
      | None -> S.Model.token_bits source.model source_slots.(i) in
    let guard = S.Arithmetic.all (List.map (fun (i, pre) ->
      check (); not' (S.Arithmetic.bits_le (bits i) (Z.pred pre))
    ) tr.pre) in
    let fixed = Array.to_list (Array.mapi (fun i value ->
      check ();
      Option.map (fun v ->
        let input = Z.sub v (Petri.delta tr i) in
        let bits = bits i in
        S.Arithmetic.bits_le bits input &&& not' (S.Arithmetic.bits_le bits (Z.pred input))
      ) value
    ) target.layout.fixed) |> List.filter_map Fun.id |> S.Arithmetic.all in
    let bound slot = (S.Model.bounds target.model).(slot) in
    let updates = Array.mapi (fun slot i ->
      check ();
      let input = bits i and delta = Petri.delta tr i in
      let output = S.Model.current_bits (S.Model.fields target.model).(slot) in
      let sums = S.Arithmetic.add_bits (Array.length output) input
        (S.Arithmetic.constant_bits (Array.length output) delta) f in
      let fits = S.Arithmetic.bits_le input (Z.sub (bound slot) delta)
        &&& not' (S.Arithmetic.bits_le input (Z.pred (Z.neg delta))) in
      let matches = Array.to_list (Array.mapi (fun bit v ->
        (asserttrue (v + 1) &&& sums.(bit)) ||| (assertfalse (v + 1) &&& not' sums.(bit))
      ) output) |> S.Arithmetic.all in
      fits &&& matches
    ) target.layout.stored |> Array.to_list |> S.Arithmetic.all in
    let relation = S.Arithmetic.all [S.Model.domain source.model; guard; fixed; updates;
      rename_variables write_target (S.Model.domain target.model)] in
    { relation; guard; source_vars = VarsSet.from_list source_vars;
      target_vars = VarsSet.from_list (List.map (fun v -> v + 1) target_vars);
      write_target; read_target; event = tr.id }

  let post (transfer : ('source, 'target) transfer) (States source : 'source states) : 'target states =
    States (and_exists_flip transfer.source_vars transfer.read_target source transfer.relation)

  let pre (transfer : ('source, 'target) transfer) (States target : 'target states) : 'source states =
    States (and_exists transfer.target_vars
      (rename_variables transfer.write_target target) transfer.relation)

  let seed (space : 'mode space) (States initial : 'mode states) =
    { space with model = S.Model.with_initial space.model initial }

  let closure ~check (space : 'mode space) : 'mode states = States (S.Explore.explore ~check space.model)

  let solve ~check ~progress ~backend plan =
    progress "multispace_compile";
    let a : a space = compile ~check backend plan.config plan.a in
    let b : b space = compile ~check backend plan.config plan.b in
    progress "multispace_close_a";
    let reached_a = closure ~check a in
    progress "multispace_transfer";
    let started = Unix.gettimeofday () in
    let conversion = compile_transfer ~check a b plan.crossing in
    let built = Unix.gettimeofday () in
    let seed_b = post conversion reached_a in
    let (States outgoing) = pre conversion (States t) in
    let (States root_a) = reached_a in
    if not (equals f (root_a &&& conversion.guard &&& not' outgoing)) then
      Status.fail Status.Bound_exceeded "enabled conversion leaves the certified destination layout";
    let applied = Unix.gettimeofday () in
    progress "multispace_close_b";
    let b = seed b seed_b in
    let reached_b = closure ~check b in
    { a; b; reached_a; reached_b; conversion;
      build_seconds = built -. started; apply_seconds = applied -. built }

  let cardinality (space : 'mode space) (States root : 'mode states) =
    Z.of_string (count_exact (S.Model.vars space.model) root)

  let count s = Z.add (cardinality s.a s.reached_a) (cardinality s.b s.reached_b)

  let state_space_metrics ~check s =
    let metric_max reached bits upper =
      let low=ref Z.zero and high=ref upper in
      while Z.lt !low !high do
        check();
        let middle=Z.succ(Z.div(Z.add !low !high)(Z.of_int 2)) in
        if equals f (reached &&& not'(S.Arithmetic.bits_le bits (Z.pred middle)))
        then high:=Z.pred middle else low:=middle
      done;
      !low in
    let mode_total_max space (States reached) =
      let slots=Array.make(Array.length space.layout.fixed)(-1) in
      Array.iteri(fun slot place->slots.(place)<-slot)space.layout.stored;
      let bounds=S.Model.bounds space.model in
      let place_bits=Array.mapi(fun place fixed->
        match fixed with
        | Some value->S.Arithmetic.constant_bits (max 1 (Z.numbits value)) value
        | None->S.Model.token_bits space.model slots.(place))space.layout.fixed in
      let upper=Array.fold_left(fun total place->
        let value=match space.layout.fixed.(place) with
          | Some value->value
          | None->bounds.(slots.(place)) in
        Z.add total value)
        Z.zero (Array.init(Array.length space.layout.fixed) Fun.id) in
      let max_width=Array.fold_left(fun width bits->max width(Array.length bits))0 place_bits in
      let extra=ref 0 and capacity=ref 1 in
      while !capacity<Array.length place_bits do incr extra;capacity:= !capacity*2 done;
      let width=max 1(max_width+ !extra) in
      let total_bits=Array.fold_left(fun total bits->S.Arithmetic.add_bits width total bits f)
        (Array.make width f)place_bits in
      metric_max reached total_bits upper in
    let transition_firings space (States reached) =
      Array.fold_left(fun total (tr:Petri.transition)->
        check();
        let enabled=List.map(fun(place,needed)->
          not'(S.Arithmetic.bits_le (S.Model.token_bits space.model place) (Z.pred needed)))tr.pre in
        Z.add total (Z.of_string(count_exact (S.Model.vars space.model) (reached &&& S.Arithmetic.all enabled))))
        Z.zero space.layout.net.transitions in
    let place_max space (States reached) place =
      match space.layout.fixed.(place) with
      | Some value->value
      | None->
        let slot=ref None in
        Array.iteri(fun i original->if original=place then slot:=Some i)space.layout.stored;
        let slot=Option.get !slot in
        metric_max reached (S.Model.token_bits space.model slot) (S.Model.bounds space.model).(slot) in
    let state_a=let States set=s.reached_a in set in
    let crossing=Z.of_string(count_exact (S.Model.vars s.a.model)
      (state_a &&& s.conversion.guard)) in
    let transitions=Z.add crossing
      (Z.add (transition_firings s.a s.reached_a) (transition_firings s.b s.reached_b)) in
    let max_tokens=Z.max (mode_total_max s.a s.reached_a) (mode_total_max s.b s.reached_b) in
    let max_place=Array.init(Array.length s.a.layout.fixed)(fun place->
      Z.max (place_max s.a s.reached_a place) (place_max s.b s.reached_b place))
      |> Array.fold_left Z.max Z.zero in
    transitions,max_tokens,max_place

  let timings s =
    ["transfer_build_seconds", `Float s.build_seconds;
     "transfer_apply_seconds", `Float s.apply_seconds]

  let decode layout local =
    let marking = Array.map (Option.value ~default:Z.zero) layout.fixed in
    Array.iteri (fun slot i -> marking.(i) <- local.(slot)) layout.stored;
    marking

  let encode (space : 'mode space) marking : 'mode states =
    if Array.length marking <> Array.length space.layout.fixed ||
       not (Array.for_all2 (fun n -> Option.fold ~none:true ~some:(Z.equal n)) marking space.layout.fixed)
    then States f
    else States (S.Model.marking space.model (Array.map (Array.get marking) space.layout.stored))

  let iter s visit =
    let visit_space : type mode. mode space -> mode states -> unit = fun space (States root) ->
      B.iter (fun bindings ->
        visit (decode space.layout (S.Model.decode space.model (fun v -> List.assoc v bindings)))
      ) (S.Model.vars space.model) root in
    visit_space s.a s.reached_a;
    visit_space s.b s.reached_b

  let local_witness ~check (space : 'mode space) (States reached : 'mode states) (States target : 'mode states) =
    S.Witness.witness ~check space.model ~reached ~target:(reached &&& target)
    |> Option.map (fun (events, markings) -> events, List.map (decode space.layout) markings)

  let witness ~check s marking =
    match local_witness ~check s.a s.reached_a (encode s.a marking) with
    | Some _ as witness -> witness
    | None ->
      match local_witness ~check s.b s.reached_b (encode s.b marking) with
      | None -> None
      | Some (events_b, (entry :: _ as markings_b)) ->
        let source = pre s.conversion (encode s.b entry) in
        (match local_witness ~check s.a s.reached_a source with
         | Some (events_a, markings_a) ->
           Some (events_a @ (s.conversion.event :: events_b), markings_a @ markings_b)
         | None -> Status.fail Status.Internal_error "missing witness for conversion source")
      | Some (_, []) -> Status.fail Status.Internal_error "empty destination witness"
end
