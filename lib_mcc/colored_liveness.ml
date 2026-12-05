open Status
open Colored_pnml

module M = Model
module S = Simulation
module IM = M.Int_map

type layout = {
  sort : M.sort;
  size : int;
  unary_places : int array;
  pair_places : int array;
  place_fields : M.sort array array;
}

type orbit = { event : int; pattern : int array; label : string }
type node = { marking : S.marking; mutable predecessors : int list;
              predecessor_set : (int, unit) Hashtbl.t }

exception Unsupported_shape
exception Exploration_limit
let require b = if not b then raise Unsupported_shape

let fields (sort : M.sort) = match sort.domain with
  | M.Product members -> members
  | _ -> [|sort|]

let same_sort (a:M.sort) (b:M.sort) = a.M.name=b.M.name && a.size=b.size && a.domain=b.domain

let rec expression_invariant sort (expr : M.expression) =
  if not (same_sort expr.sort sort ||
    (match expr.sort.domain with
     | M.Product members -> Array.for_all (same_sort sort) members
     | _ -> false)) then false
  else match expr.value with
  | M.Variable _ | M.All -> true
  | M.Tuple terms -> Array.for_all (expression_invariant sort) terms
  | M.Subset ranks ->
    List.length ranks=expr.sort.size &&
    List.sort_uniq Int.compare ranks=List.init expr.sort.size Fun.id
  | M.Constant _ | M.Shift _ | M.Alternatives _ -> false

let rec multiset_invariant sort = function
  | M.Number(_,expr) -> expression_invariant sort expr
  | M.Add terms -> List.for_all (multiset_invariant sort) terms
  | M.Subtract(first,rest) -> multiset_invariant sort first &&
      List.for_all (multiset_invariant sort) rest

let rec guard_invariant sort = function
  | M.True -> true
  | M.And terms | M.Or terms -> List.for_all (guard_invariant sort) terms
  | M.Compare((M.Eq|M.Ne),left,right) ->
    expression_invariant sort left && expression_invariant sort right
  | M.Compare _ -> false

let permute_rank (sort:M.sort) fields _size rank a b =
  let tuple=M.decode fields rank in
  Array.iteri(fun i field->
    if same_sort sort field then
      tuple.(i)<-(if tuple.(i)=a then b else if tuple.(i)=b then a else tuple.(i)))fields;
  Array.fold_left(fun rank (field,value)->rank*field.M.size+value)0
    (Array.mapi(fun i field->field,tuple.(i))fields)

let invariant_initial ~check (sort:M.sort) (model : M.t) =
  Array.for_all(fun (place:M.place)->
    let place_fields=fields place.sort in
    let ranks=place.sort.size in
    let initial rank=Option.value ~default:Z.zero (IM.find_opt rank place.initial) in
    let valid=ref true in
    for a=0 to sort.size-2 do
      for rank=0 to ranks-1 do
        check();
        let renamed=permute_rank sort place_fields ranks rank a (a+1) in
        if not(Z.equal (initial rank) (initial renamed)) then valid:=false
      done
    done;
    !valid)model.places

(* Certify the full symmetric group on one finite color sort. The proof is
   syntactic: the initial bags are invariant and all arcs/guards commute with
   every color permutation. Places may be unary or binary relations over the
   sort; higher-arity relations are left to the ordinary importer. *)
let certify ~check (model : M.t) =
  let candidates=Array.to_list model.variables
    |> List.filter(fun (sort:M.sort)->sort.size>1)
    |> List.sort_uniq(fun a b->String.compare a.M.name b.M.name) in
  List.find_map(fun sort->
    try
      require(match sort.M.domain with M.Enumeration _->true | _->false);
      require(Array.for_all(same_sort sort)model.variables);
      let place_fields=Array.map(fun (place:M.place)->fields place.sort)model.places in
      Array.iter(fun members->
        check();require(Array.for_all(same_sort sort)members);
        require(Array.length members=1 || Array.length members=2))place_fields;
      Array.iter(fun (event:M.event)->
        check();
        require(List.for_all(fun variable->same_sort sort model.variables.(variable))event.variables);
        require(guard_invariant sort event.guard);
        List.iter(fun (arc:M.arc)->require(multiset_invariant sort arc.inscription))
          (event.inputs@event.outputs))model.events;
      require(invariant_initial ~check sort model);
      Some {sort;size=sort.size;
        unary_places=Array.to_list(Array.mapi(fun i members->if Array.length members=1 then Some i else None)place_fields)
          |> List.filter_map Fun.id |> Array.of_list;
        pair_places=Array.to_list(Array.mapi(fun i members->if Array.length members=2 then Some i else None)place_fields)
          |> List.filter_map Fun.id |> Array.of_list;
        place_fields}
    with Unsupported_shape->None) candidates

let restricted_growth n emit =
  if n=0 then emit [||] else begin
    let pattern=Array.make n 0 in
    let rec fill index maximum =
      if index=n then emit(Array.copy pattern)
      else for color=0 to maximum+1 do
        pattern.(index)<-color;
        fill(index+1)(max maximum color)
      done in
    fill 1 0
  end

let orbit_key event pattern =
  string_of_int event^":"^String.concat "," (Array.to_list(Array.map string_of_int pattern))

let event_orbits ~check (model:M.t) =
  let static=Array.mapi(fun p _->M.constant_marking model p)model.places in
  let initial=S.initial model in
  let orbits=ref [] and by_key=Hashtbl.create 32 in
  Array.iteri(fun ei (event:M.event)->
    check();
    require(List.length event.variables<=5);
    restricted_growth (List.length event.variables) (fun pattern->
      check();
      let env=Array.make(Array.length model.variables)(-1) in
      List.iteri(fun i variable->env.(variable)<-pattern.(i))event.variables;
      let enabled_guard=M.check_guard ~check env event.guard in
      if enabled_guard then begin
        let pre=Bindings.bags ~check env event.inputs in
        let fixed=IM.filter(fun place _->static.(place))pre in
        if S.enabled initial fixed then begin
          let key=orbit_key ei pattern in
          if not(Hashtbl.mem by_key key)then begin
            let orbit={event=ei;pattern;label=event.id^"["^
              String.concat ","(Array.to_list(Array.map string_of_int pattern))^"]"} in
            Hashtbl.add by_key key (List.length !orbits);
            orbits:=orbit::!orbits
          end
        end
      end))model.events;
  let orbits=Array.of_list(List.rev !orbits) in
  Hashtbl.clear by_key;
  Array.iteri(fun index orbit->Hashtbl.add by_key (orbit_key orbit.event orbit.pattern) index)orbits;
  orbits,by_key

let graph_view (layout:layout) (marking:S.marking) =
  let n=layout.size and unary=layout.unary_places and pairs=layout.pair_places in
  let vertex=Array.make_matrix n (Array.length unary+Array.length pairs) Z.zero in
  Array.iteri(fun i place->
    IM.iter(fun rank amount->vertex.(rank).(i)<-amount)marking.bags.(place))unary;
  let matrices=Array.map(fun _->Array.make_matrix n n Z.zero)pairs in
  Array.iteri(fun layer place->
    IM.iter(fun rank amount->
      let left=rank/n and right=rank mod n in
      matrices.(layer).(left).(right)<-amount)marking.bags.(place))pairs;
  (* Add each relation's diagonal to the vertex color. *)
  Array.iteri(fun layer matrix->
    Array.iteri(fun color row->vertex.(color).(Array.length unary+layer)<-row.(color))matrix)matrices;
  vertex,matrices

let canonical_order ~check ~fixed_count (layout:layout) marking =
  let vertex,matrices=graph_view layout marking in
  let n=layout.size in
  let base=Array.init n(fun i->
    (if i<fixed_count then [Z.of_int(i+1)] else [Z.zero]) @ Array.to_list vertex.(i)) in
  let code order =
    let values=ref [] in
    Array.iter(fun v->values:=List.rev_append base.(v) !values)order;
    Array.iter(fun matrix->Array.iter(fun i->Array.iter(fun j->
      values:=matrix.(i).(j)::!values)order)order)matrices;
    List.rev !values in
  let compare_code a b=Stdlib.compare a b in
  let branch_count=ref 0 in
  let assign signatures =
    let sorted=Array.to_list signatures |> List.sort_uniq compare in
    let ids=Hashtbl.create(List.length sorted)in
    List.iteri(fun i signature->Hashtbl.add ids signature i)sorted;
    Array.map(fun signature->Hashtbl.find ids signature)signatures,
      List.length sorted in
  let refine colors =
    let rec pass colors classes =
      check();
      let signatures=Array.init n(fun v->
        let relation=Array.to_list(Array.map(fun matrix->
          let outgoing=Array.make classes Z.zero and incoming=Array.make classes Z.zero in
          Array.iteri(fun w color->
            outgoing.(color)<-Z.add outgoing.(color)matrix.(v).(w);
            incoming.(color)<-Z.add incoming.(color)matrix.(w).(v))colors;
          Array.to_list outgoing @ Array.to_list incoming)matrices) in
        colors.(v),base.(v),relation) in
      let next,count=assign signatures in
      if count=classes then next else pass next count in
    pass colors (Array.fold_left max (-1)colors+1) in
  let twins a b =
    base.(a)=base.(b) && Array.for_all(fun matrix->
      Z.equal matrix.(a).(a) matrix.(b).(b) &&
      Z.equal matrix.(a).(b) matrix.(b).(a) &&
      let same=ref true in
      for other=0 to n-1 do
        if other<>a && other<>b then begin
          if not(Z.equal matrix.(a).(other) matrix.(b).(other) &&
                 Z.equal matrix.(other).(a) matrix.(other).(b))then same:=false
        end
      done;
      !same)matrices in
  let best=ref None in
  let rec search colors =
    incr branch_count;
    if !branch_count>20_000 then raise Exploration_limit;
    let colors=refine colors in
    let classes=Hashtbl.create n in
    Array.iteri(fun v c->Hashtbl.replace classes c (v::Option.value ~default:[] (Hashtbl.find_opt classes c)))colors;
    let tied=Hashtbl.to_seq_values classes |> List.of_seq |> List.filter(fun xs->List.length xs>1) in
    let branch_class=List.find_opt(fun members->
      not(List.for_all(fun a->List.for_all(fun b->a=b || twins a b)members)members))tied in
    match branch_class with
    | None->
      let rest=Hashtbl.to_seq classes |> List.of_seq
        |> List.sort(fun(a,_)(b,_)->Int.compare a b)
        |> List.concat_map(fun(_,members)->List.sort Int.compare(List.filter(fun v->v>=fixed_count)members))
        |> Array.of_list in
      let order=Array.init n(fun i->if i<fixed_count then i else rest.(i-fixed_count)) in
      let candidate=code order in
      (match !best with
       | None->best:=Some(candidate,order)
       | Some(previous,_) when compare_code candidate previous<0->best:=Some(candidate,order)
       | _->())
    | Some members->
      let fresh=Array.fold_left max (-1)colors+1 in
      List.iter(fun v->
        check();let individualized=Array.copy colors in individualized.(v)<-fresh;
        search individualized)members in
  let initial,_=assign base in
  search initial;
  match !best with Some(_,order)->order | None->assert false

let normalize ~check ~fixed_count (layout:layout) marking =
  let n=layout.size in
  let order=canonical_order ~check ~fixed_count layout marking in
  let renaming=Array.make n (-1) in
  Array.iteri(fun canonical original->renaming.(original)<-canonical)order;
  let bags=Array.make(Array.length layout.place_fields)IM.empty in
  Array.iteri(fun place fields->
    let source=marking.S.bags.(place) in
    IM.iter(fun rank count->
      let destination=match Array.length fields with
        | 1->renaming.(rank)
        | 2->renaming.(rank/n)*n+renaming.(rank mod n)
        | _->assert false in
      bags.(place)<-IM.add destination count bags.(place))source)layout.place_fields;
  let normalized=S.of_bags bags in
  let buffer=Buffer.create 2048 in
  Array.iteri(fun place bag->
    Buffer.add_string buffer(string_of_int place);Buffer.add_char buffer ':';
    IM.iter(fun rank count->
      Buffer.add_string buffer(string_of_int rank);Buffer.add_char buffer '=';
      Buffer.add_string buffer(Z.to_string count);Buffer.add_char buffer ',')bag;
    Buffer.add_char buffer ';')bags;
  normalized,Buffer.contents buffer

let solve ~start ~parsed ~check
    ~(progress : ?details:(string * Yojson.Safe.t) list -> string -> string option -> unit)
    ~memory_bytes (model:M.t) =
  try
    let layout=match certify ~check model with Some layout->layout | None->raise Unsupported_shape in
    progress "prepare" (Some "colored_permutation_symmetry");
    let orbits,orbit_ids=event_orbits ~check model in
    let selection=`Assoc["reason",`String "certified_colored_sort_permutation";
      "implementation",`String "colored_symmetry_liveness";"variables",`Null;
      "symmetry",`Assoc["sort",`String layout.sort.name;"size",`Int layout.size;
        "group",`String("S"^string_of_int layout.size);
        "action",`String "global_color_renaming_in_unary_and_binary_places";
        "transition_orbits",`Int(Array.length orbits)]] in
    Progress.write "auto-strategy-history.json" (`List[selection]);
    let plans=S.prepare ~check model in
    let capacity=max 1(min 100_000 (memory_bytes/(32*1024))) in
    let pattern event env =
      let values=Array.of_list(List.map(fun variable->env.(variable))model.events.(event).variables) in
      let renaming=Hashtbl.create(Array.length values) and next=ref 0 in
      Array.map(fun color->match Hashtbl.find_opt renaming color with
        | Some name->name
        | None->let name= !next in incr next;Hashtbl.add renaming color name;name)values in
    let orbit_size orbit=Array.fold_left max (-1)orbit.pattern+1 in
    let state_counts=ref [] and failures=ref [] and checked_orbits=ref 0 in
    let max_fixed=Array.fold_left(fun n orbit->max n (orbit_size orbit))0 orbits in
    for fixed_count=0 to max_fixed do
      let selected=Array.to_list(Array.mapi(fun i orbit->i,orbit)orbits)
        |>List.filter(fun(_,orbit)->orbit_size orbit=fixed_count) in
      if selected<>[] then begin
        check();
        Gc.full_major();
        let local_orbits=Array.of_list(List.map snd selected) in
        let initial,initial_key=normalize ~check ~fixed_count layout (S.initial model) in
        let nodes=ref(Array.make 1024 {marking=initial;predecessors=[];predecessor_set=Hashtbl.create 1})
        and edge_count=ref 0 and count=ref 0 in
        let ensure index =
          if index>=Array.length !nodes then begin
            let bigger=Array.make (max (index+1) (2*Array.length !nodes)) (!nodes).(0) in
            Array.blit !nodes 0 bigger 0 !count;nodes:=bigger
          end in
        let append marking =
          if !count>=capacity then raise Exploration_limit;
          ensure !count;
          (!nodes).(!count)<-{marking;predecessors=[];predecessor_set=Hashtbl.create 8};
          let index= !count in incr count;index in
        ignore(append initial);
        let states=Hashtbl.create 1024 in Hashtbl.add states initial_key 0;
        let pending=Queue.create() in Queue.add 0 pending;
        let targets=Array.make(Array.length local_orbits)[]
        and target_sets=Array.init(Array.length local_orbits)(fun _->Hashtbl.create 128) in
        let targets_by_event=Array.make(Array.length model.events)[] in
        Array.iteri(fun local orbit->
          targets_by_event.(orbit.event)<-local::targets_by_event.(orbit.event))local_orbits;
        while not(Queue.is_empty pending)do
          check();
          let source=Queue.take pending in
          let node=(!nodes).(source) in
          let local_targets=Hashtbl.create 32 in
          Array.iteri(fun ei event_plan->
            S.each_firing ~check model event_plan node.marking (fun env next->
              check();
              let label=orbit_key ei (pattern ei env) in
              if not(Hashtbl.mem orbit_ids label)then
                fail Internal_error ("unclassified colored transition orbit "^label);
              List.iter(fun local->
                let orbit=local_orbits.(local) in
                let enabled=List.for_all2(fun variable color->env.(variable)=color)
                    model.events.(ei).variables (Array.to_list orbit.pattern) in
                if enabled && not(Hashtbl.mem target_sets.(local)source)then begin
                  Hashtbl.add target_sets.(local)source();targets.(local)<-source::targets.(local)
                end)targets_by_event.(ei);
              let normalized,key=normalize ~check ~fixed_count layout next in
              let target=match Hashtbl.find_opt states key with
                | Some target->target
                | None->let target=append normalized in Hashtbl.add states key target;Queue.add target pending;target in
              if not(Hashtbl.mem local_targets target)then begin
                Hashtbl.add local_targets target();
                if !edge_count>=5_000_000 then raise Exploration_limit;
                incr edge_count;
                let destination=(!nodes).(target) in
                if not(Hashtbl.mem destination.predecessor_set source)then begin
                  Hashtbl.add destination.predecessor_set source();
                  destination.predecessors<-source::destination.predecessors
                end
              end))plans;
          if !count mod 1000=0 then progress ~details:["fixed_colors",`Int fixed_count;
              "states",`Int !count;"orbits",`Int(Array.length local_orbits)]
            "solve" (Some "colored_symmetry_quotient")
        done;
        let local_failures=ref [] in
        Array.iteri(fun local seeds->
          let seen=Array.make !count false and work=Queue.create() in
          List.iter(fun state->if not seen.(state)then(begin seen.(state)<-true;Queue.add state work end))seeds;
          let reached=ref 0 in
          while not(Queue.is_empty work)do
            check();let target=Queue.take work in incr reached;
            List.iter(fun previous->if not seen.(previous)then begin
              seen.(previous)<-true;Queue.add previous work end)(!nodes).(target).predecessors
          done;
          incr checked_orbits;
          if !reached<> !count then local_failures:=local_orbits.(local).label::!local_failures
        )targets;
        failures:=List.rev_append !local_failures !failures;
        state_counts:=(`Assoc["fixed_colors",`Int fixed_count;"states",`Int !count])::!state_counts;
      end
    done;
    let answer= !failures=[] in
    Progress.verdict("Liveness",`Bool answer);
    progress ~details:["quotient_runs",`List(List.rev !state_counts);
      "transition_orbits",`Int(Array.length orbits);
      "live_orbits",`Int(!checked_orbits-List.length !failures);
      "counterexample_orbits",`List(List.rev_map(fun x->`String x)!failures)]
      "properties" (Some "colored_symmetry_liveness_complete");
    let finished=Unix.gettimeofday() in
    Some(`Assoc["reason",`String "certified_colored_sort_permutation";
      "implementation",`String "colored_symmetry_liveness";"states",`Null;
      "deadlocks",`Null;"nodes",`Null;"variables",`Null;
      "verdicts",`Assoc["Liveness",`Bool answer];
      "reachability_complete",`Bool true;"trace",`Null;
      "proof",`Assoc["kind",`String "permutation_quotient_liveness";
        "sort",`String layout.sort.name;"sort_size",`Int layout.size;
        "transition_orbits",`Int(Array.length orbits);"quotient_runs",`List(List.rev !state_counts);
        "live_orbits",`Int(!checked_orbits-List.length !failures);
        "non_live_orbits",`List(List.rev_map(fun x->`String x)!failures)];
      "auto_strategy",selection;"auto_strategy_history",`List[selection];
      "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float 0.;
        "solve",`Float(Unix.gettimeofday()-.parsed);"properties",`Float 0.;
        "count_exact",`Float(Unix.gettimeofday()-.finished)]])
  with
  | Unsupported_shape | Exploration_limit -> None
