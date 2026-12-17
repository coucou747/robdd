module Model = Colored_pnml.Model
module Simulation = Colored_pnml.Simulation

type result = {
  remaining:Property.t list;
  answers:(string, Yojson.Safe.t) Hashtbl.t;
  dead_events:string list;
  empty_places:string list;
}

(* A common rotation of one enumeration is an automorphism if all guards,
   inscriptions, and the initial marking commute with it. A singleton
   occupied tuple gives a cheap, equivariant choice of origin. *)
let rotation ?(complete=false) ~check (model:Model.t) =
  let open Model in
  let rec contains name sort =
    sort.name=name || match sort.domain with
    | Product fields->Array.exists (contains name) fields
    | _->false in
  let supported name =
    let rec expression expr =
      match expr.value with
      | Constant _ | Subset _->not(contains name expr.sort)
      | Variable _ | All->true
      | Shift(arg,offset)->
        (not(contains name expr.sort) ||
         (expr.sort.name=name && arg.sort=expr.sort && offset>= -1 && offset<=1)) && expression arg
      | Tuple fields->Array.for_all expression fields
      | Alternatives xs->List.for_all expression xs in
    let rec multiset = function
      | Number(_,expr)->expression expr
      | Add xs->List.for_all multiset xs
      | Subtract(x,xs)->multiset x && List.for_all multiset xs in
    let rec guard = function
      | True->true
      | And xs | Or xs->List.for_all guard xs
      | Compare((Eq|Ne),left,right)->
        expression left && expression right &&
        (not(contains name left.sort || contains name right.sort) || left.sort=right.sort)
      | Compare(_,left,right)->not(contains name left.sort || contains name right.sort) in
    Array.for_all(fun (event:event)->
      check();
      guard event.guard && List.for_all(fun arc->multiset arc.inscription)(event.inputs@event.outputs))model.events in
  let rec candidates acc sort = match sort.domain with
    | Enumeration _ when sort.size>1->sort::acc
    | Product fields->Array.fold_left candidates acc fields
    | _->acc in
  let rec rank_map name shift sort rank =
    if sort.name=name then (rank+shift) mod sort.size else
    match sort.domain with
    | Product fields when contains name sort->
      let tuple=decode fields rank in
      let value=ref 0 in
      Array.iteri(fun i field->value:= !value*field.size+rank_map name shift field tuple.(i))fields;
      !value
    | _->rank in
  let rec origin name sort rank =
    if sort.name=name then Some rank else match sort.domain with
    | Product fields when contains name sort->
      let tuple=decode fields rank in
      Array.find_map Fun.id (Array.mapi(fun i field->origin name field tuple.(i))fields)
    | _->None in
  let colors=Array.fold_left(fun xs (place:place)->candidates xs place.sort)[]model.places
    |> List.sort_uniq (fun a b->String.compare a.name b.name) in
  List.find_map(fun sort->
    let rename shift place bag =
      Int_map.fold(fun rank n renamed->
        check();Int_map.add (rank_map sort.name shift place.sort rank) n renamed)bag Int_map.empty in
    if not(supported sort.name) ||
       not(Array.for_all(fun (place:place)->not(contains sort.name place.sort) ||
         Int_map.equal Z.equal place.initial (rename 1 place place.initial))model.places)
    then None else
    let indices=Array.to_list(Array.mapi(fun i (place:place)->i,place.sort)model.places)
      |> List.filter(fun (_,s)->contains sort.name s) in
    Some(fun (marking:Simulation.marking)->
      let move color =
        let bags=Array.copy marking.bags in
        List.iter(fun (i,_)->bags.(i)<-rename color model.places.(i) bags.(i))indices;
        Simulation.of_bags bags in
      let origin=List.find_map(fun (i,s)->
        let bag=marking.bags.(i) in
        match Int_map.choose_opt bag with
        | Some(rank,_) when Int_map.cardinal bag=1->origin sort.name s rank
        | _->None)indices in
      match origin with
      | Some 0->marking,sort.size
      | Some color->move (sort.size-color),sort.size
      | None when not complete->marking,1
      | None->
        let compare a b=Array.compare (Int_map.compare Z.compare) a.Simulation.bags b.Simulation.bags in
        let best=ref marking and period=ref 1 and done_=ref false in
        while !period<sort.size && not !done_ do
          check();
          let other=move !period in
          if compare other marking=0 then done_:=true else begin
            if compare other !best<0 then best:=other;
            incr period
          end
        done;
        !best,!period))colors

let target property =
  Property.reachability_witness Property.marking_predicate property.Property.formula

let explore ~check ~deadline ?key ~starts ~publish model requests =
  let exception Exhausted in
  let check ()=check();if Unix.gettimeofday()>=deadline then raise Exhausted in
  let seen=Simulation.States.create 64 and pending=Queue.create () in
  let key=Option.value ~default:Fun.id key in
  let limit=max 1 (min 2048 (262_144/max 1 (Array.length model.Model.places))) in
  try
    let plans=Simulation.prepare ~check model in
    let event=Hashtbl.create (Array.length plans) in
    Array.iteri(fun i (e:Model.event)->Hashtbl.replace event e.id i)model.events;
    let place=Colored_input.place_lookup model in
    let compile=Property.concrete_predicate_with
      ~tokens:(fun (marking,_) ids->List.fold_left(fun n id->
        Z.add n (Simulation.token_total marking (place id)))Z.zero ids)
      ~fireable:(fun ids->
        let indices=List.map (Hashtbl.find event) ids in
        fun (_,enabled)->List.exists(fun i->Lazy.force enabled.(i))indices) in
    let open_queries=ref(List.map(fun (id,goal,answer)->id,goal,answer,compile goal)requests) in
    let observe marking =
      let enabled=Array.map(fun plan->
        lazy(Option.is_some(Simulation.first_firing ~check model plan marking)))plans in
      open_queries:=List.filter(fun (id,_,answer,holds)->
        if holds(marking,enabled) then (publish id answer None;false) else true)!open_queries in
    let add marking =
      check();
      if !open_queries<>[] then begin
        let canonical=key marking in
        if not(Simulation.States.mem seen canonical) then begin
          observe marking;
          if !open_queries<>[] then begin
            if Simulation.States.length seen>=limit then raise Exhausted;
            Simulation.States.add seen canonical ();
            Queue.add marking pending
          end
        end
      end in
    add(Simulation.initial model);
    List.iter add starts;
    while !open_queries<>[] && not(Queue.is_empty pending) do
      check();
      let marking=Queue.take pending in
      Array.iter(fun plan->
        if !open_queries<>[] then
          Simulation.each_projected_firing ~check model plan marking (fun _ next->add next))plans
    done;
    List.iter(fun (id,goal,answer,_)->publish id (not answer) (Some goal))!open_queries
  with Exhausted | Model.Unsupported _->()

let aggregate_dead_events ~check ~deadline (model:Model.t) =
  let exception Exhausted in
  let exception Variable_weight in
  let check ()=check();if Unix.gettimeofday()>=deadline then raise Exhausted in
  let count=Array.length model.places in
  if count>256 || Array.length model.events>100_000/max 1 count then [] else
  try
    let arcs=List.map(fun (arc:Model.arc)->
      check();
      match Model.fixed_count arc.inscription with
      | Some weight->arc.place,weight
      | None->raise Variable_weight) in
    let places=Array.map(fun (place:Model.place)->
      let tokens=Model.Int_map.fold(fun _ n total->Z.add total n)place.initial Z.zero in
      ({Petri.id=place.id;initial=tokens}:Petri.place))model.places in
    let transitions=Array.map(fun (event:Model.event)->
      check();Petri.Arcs.transition event.id (arcs event.inputs) (arcs event.outputs))model.events in
    let net=Petri.{places;transitions;metadata=[]} in
    let initial=Petri.initial net in
    let structure=Ltl_structure.analyze ~check net in
    let incidence=Petri_reduction.Incidence.make (Petri.reduction_net net) in
    let vectors=Petri_reduction.Invariants.basis ~check incidence in
    let sums=Marking_facts.sums ~check ~initial ~vectors structure.sums in
    let impossible=Marking_facts.guard_checker ~check ~limits:structure.bounds sums in
    Array.fold_left(fun found (event:Petri.transition)->
      check();if impossible event.pre then event.id::found else found)[] transitions
  with Exhausted | Variable_weight->[]

let run ~check ~available ~deadline ~structural
    ~(progress : ?details:(string * Yojson.Safe.t) list -> string -> string option -> unit)
    ~prove original queries =
  let answers=Hashtbl.create (List.length queries) and dead=Hashtbl.create 16
  and empty=Hashtbl.create 16 and constants=Hashtbl.create 16
  and forbidden=Hashtbl.create 16 in
  let seeds=ref [] in
  let on_witness marking =
    if not(List.exists((==)marking) !seeds) then seeds:=marking::!seeds in
  let pending ()=List.filter(fun (p:Property.t)->not(Hashtbl.mem answers p.id))queries in
  let add_absence goal =
    Hashtbl.replace forbidden goal ();
    Property_optimization.absent_parts (function
      | Property.Fireable ids->List.iter(fun id->Hashtbl.replace dead id ())ids
      | Property.Le(Property.Constant n,Property.Tokens ids) when Z.equal n Z.one->
        List.iter(fun id->Hashtbl.replace empty id ())ids
      | Property.Neg(Property.Le(Property.Tokens ids,Property.Constant n)) when Z.equal n Z.zero->
        List.iter(fun id->Hashtbl.replace empty id ())ids
      | _->())goal in
  let publish id answer absent =
    match Hashtbl.find_opt answers id with
    | Some previous when previous=`Bool answer->()
    | Some _->Status.fail Internal_error ("conflicting colored verdict for "^id)
    | None->
      Option.iter add_absence absent;
      Hashtbl.add answers id (`Bool answer);
      Progress.verdict(id,`Bool answer) in
  let current () =
    let rewrite=Property_optimization.rewrite ~check ~absent:(Hashtbl.mem forbidden) ~dead:(Hashtbl.mem dead)
      ~constant:(Hashtbl.find_opt constants) in
    List.map(fun (p:Property.t)->{p with formula=rewrite p.formula})(pending ()) in
  let reduce model = if not structural then None else
    let old_constants=Hashtbl.length constants and old_events=Array.length model.Model.events in
    List.iter(fun id->Hashtbl.replace dead id ())
      (aggregate_dead_events ~check ~deadline:(min deadline (Unix.gettimeofday()+.2.)) model);
    let empty_indices=Array.fold_left(fun (i,indices) (place:Model.place)->
      if Hashtbl.mem empty place.id then begin
        if not(Model.Int_map.is_empty place.initial) then
          Status.fail Internal_error "certified empty colored place is initially marked";
        i+1,Model.Int_set.add i indices
      end else i+1,indices)(0,Model.Int_set.empty)model.places |> snd in
    let static,disabled=Colored_pnml.Unfold.static_markings ~empty:empty_indices ~check
      ~disabled:(Hashtbl.mem dead) model in
    Array.iteri(fun i (place:Model.place)->
      if static.(i) then begin
        let n=Model.Int_map.fold(fun _ n total->Z.add n total)place.initial Z.zero in
        Hashtbl.replace constants place.id n;
        if Z.equal n Z.zero then Hashtbl.replace empty place.id ()
      end)model.places;
    let events=Array.to_list(Array.mapi(fun i (event:Model.event)->
      if disabled.(i) then (Hashtbl.replace dead event.id ();None)
      else Some event)model.events) |> List.filter_map Fun.id |> Array.of_list in
    if old_events=Array.length events && old_constants=Hashtbl.length constants then None
    else Some {model with events} in
  let prove ~pass model =
    List.iter(fun (p:Property.t)->match p.formula with
      | Property.True->publish p.id true None
      | Property.False->publish p.id false None
      | _->())(current ());
    if pass=1 && pending ()<>[] then
      prove model (current ()) ~on_answer:(fun id value->match value with
        | `Bool answer->publish id answer None | _->assert false) ~on_absence:add_absence ~on_witness in
  let split (model:Model.t) key =
    let supports=Array.map(fun (event:Model.event)->
      List.map(fun (arc:Model.arc)->arc.place)(event.inputs@event.outputs))model.events in
    let partition=Problem_graph.certify_supports ~check ~places:(Array.length model.places)
      ~disabled:(fun _->false) supports in
    let place=Colored_input.place_lookup model and events=Hashtbl.create (Array.length model.events) in
    Array.iteri(fun i (event:Model.event)->Hashtbl.add events event.id i)model.events;
    let rec places acc = function
      | Property.Constant _->acc
      | Property.Tokens ids->List.fold_left(fun acc id->place id::acc)acc ids
      | Property.Sum xs | Property.Product xs->List.fold_left places acc xs
      | Property.Difference(a,b)->places (places acc a) b in
    let rec components acc = function
      | Property.Le(a,b)->
        List.fold_left(fun acc p->partition.place_component.(p)::acc)acc (places (places [] a) b)
      | Property.Fireable ids->List.fold_left(fun acc id->
          partition.transition_component.(Hashtbl.find events id)::acc)acc ids
      | Property.And xs | Property.Or xs->List.fold_left components acc xs
      | Property.Neg x->components acc x
      | _->acc in
    let groups=Hashtbl.create 8 in
    let summarize ~check component terms =
      let events=Array.to_list(Array.mapi(fun i event->
        if partition.transition_component.(i)=component then Some event else None)model.events)
        |> List.filter_map Fun.id |> Array.of_list in
      let local={model with events} in
      let plans=Simulation.prepare ~check local in
      Additive_reachability.tuples ~check ~terms ~tokens:Simulation.token_total
        ~initial:(Simulation.initial local) ~successors:(fun marking emit->
          Array.iter(fun plan->Simulation.each_projected_firing ~check local plan marking
            (fun _ next->emit next))plans) in
    List.iter(fun (p:Property.t)->
      Option.iter(fun (goal,answer)->
        let scope=List.sort_uniq Int.compare (components [] goal) in
        let composed=if List.length scope>=2 && Property.cardinality_predicate goal then
            Additive_reachability.decide ~check ~deadline:(min deadline (Unix.gettimeofday()+.0.5))
              ~place ~owner:(Array.get partition.place_component) ~summarize goal
          else None in
        match composed with
        | Some true->publish p.id answer None
        | Some false->publish p.id (not answer) (Some goal)
        | None->
          let peers=Option.value ~default:[] (Hashtbl.find_opt groups scope) in
          Hashtbl.replace groups scope ((p.id,goal,answer)::peers))(target p))(current ());
    let work=Hashtbl.to_seq groups |> List.of_seq |> List.sort compare in
    let count=List.length work in
    List.iteri(fun i (scope,requests)->
      let small=List.length scope-(if List.mem Problem_graph.global_component scope then 1 else 0)
        <partition.component_count in
      if available () && (small || Option.is_some key) then begin
        let events=Array.to_list(Array.mapi(fun i event->
          if List.mem partition.transition_component.(i) scope then Some event else None)model.events)
          |> List.filter_map Fun.id |> Array.of_list in
        let now=Unix.gettimeofday() in
        let until=now+.min 5. ((deadline-.now)/.float_of_int (count-i)) in
        progress ~details:["components",`Int(List.length scope);"transitions",`Int(Array.length events)]
          "properties" (Some "colored_closed_components");
        (* The product certificate makes each projected witness reachable
           with the omitted components held at their initial marking. *)
        let starts=List.rev_map(fun (marking:Simulation.marking)->
          if not small then marking else
          Simulation.of_bags(Array.mapi(fun p (place:Model.place)->
            if List.mem partition.place_component.(p) scope then marking.bags.(p)
            else place.initial)model.places)) !seeds in
        explore ~check ~deadline:until ?key ~starts ~publish {model with events} requests
      end)work in
  ignore(Property_optimization.run ~check ~available ~pending ~prove ~reduce
    ~symmetry:(fun model->Option.map(fun orbit marking->fst(orbit marking))(rotation ~check model))
    ~split original);
  let remaining=current () in
  let names table=Hashtbl.to_seq_keys table |> List.of_seq |> List.sort String.compare in
  {remaining;answers;dead_events=names dead;empty_places=names empty}

type graph_summary = {
  states:Z.t;
  transitions:Z.t;
  deadlocks:Z.t;
  maximum:Z.t;
  maximum_sum:Z.t;
  liveness:bool option;
  orbits:int;
}

let exact_graph ~check ~deadline ~count ?seed (model:Model.t) =
  let exception Exhausted in
  let exception Deadlock in
  let check ()=check();if Unix.gettimeofday()>=deadline then raise Exhausted in
  let limit=max 1 (min 4096 (262_144/max 1 (Array.length model.places))) in
  try
    let plans=Simulation.prepare ~check model in
    (* An orbit of markings can change the identity of an enabled binding.
       Keep concrete markings when checking liveness of individual bindings. *)
    let concrete m=m,1 in
    let orbit=if count then Option.value ~default:concrete (rotation ~complete:true ~check model)
      else concrete in
    let queue=Queue.create () and ids=Simulation.States.create 128 in
    let predecessors=Array.make limit [] in
    let enabled=Array.init (Array.length plans) (fun _->Hashtbl.create 8) in
    let states=ref Z.zero and transitions=ref Z.zero and maximum=ref Z.zero
    and maximum_sum=ref Z.zero and deadlocks=ref Z.zero and edges=ref 0 in
    let initial=Option.value ~default:(Simulation.initial model)seed in
    let binding event env=List.map (Array.get env) model.events.(event).variables in
    let binding_count=ref 0 in
    if not count then begin
      let open Colored_pnml in
      let fixed,dead=Unfold.static_markings ~check model in
      Array.iteri(fun event definition->
        if not dead.(event) then begin
          let search=Bindings.prepare ~check model definition in
          let env=Array.make (Array.length model.variables) (-1) in
          Bindings.complete ~check search env (fun env->
            check();
            let pre=Bindings.bags ~check env definition.Model.inputs
              |> Model.Int_map.filter(fun p _->fixed.(p)) in
            if Simulation.enabled initial pre then begin
              incr binding_count;
              if !binding_count>4096 then raise Exhausted;
              Hashtbl.replace enabled.(event) (binding event env) []
            end)
        end)model.events
    end;
    let add marking =
      check();
      let key,weight=orbit marking in
      match Simulation.States.find_opt ids key with
      | Some id->id
      | None->
        let id=Simulation.States.length ids in
        if id=limit then raise Exhausted;
        Simulation.States.add ids key id;
        states:=Z.add !states (Z.of_int weight);
        Queue.add (id,marking,weight) queue;
        id in
    ignore(add initial);
    while not(Queue.is_empty queue) do
      check();
      let id,marking,weight=Queue.take queue in
      if count then begin
        let sum=Array.fold_left(fun total bag->Model.Int_map.fold(fun _ n total->
          maximum:=Z.max !maximum n;Z.add total n)bag total)Z.zero marking.Simulation.bags in
        maximum_sum:=Z.max !maximum_sum sum
      end;
      let successors=Hashtbl.create 16 and live=ref false in
      Array.iteri(fun event plan->
        check();
        Simulation.each_firing ~check model plan marking (fun env next->
          check();incr edges;
          if !edges>200_000 then raise Exhausted;
          live:=true;
          if count then transitions:=Z.add !transitions (Z.of_int weight)
          else begin
            let key=binding event env in
            match Hashtbl.find_opt enabled.(event) key with
            | Some (first::_) when first=id->()
            | Some seeds->Hashtbl.replace enabled.(event) key (id::seeds)
            | None->raise Exhausted
          end;
          let target=add next in
          if not count then Hashtbl.replace successors target ()))plans;
      if not !live then begin
        if count then deadlocks:=Z.add !deadlocks (Z.of_int weight)
        else if !binding_count>0 then raise Deadlock
      end;
      Hashtbl.iter(fun target ()->predecessors.(target)<-id::predecessors.(target))successors
    done;
    let orbits=Simulation.States.length ids in
    let reaches_everywhere starts =
      let seen=Array.make orbits false and todo=Stack.create () and visited=ref 0 in
      let add i=if not seen.(i) then begin seen.(i)<-true;incr visited;Stack.push i todo end in
      List.iter add starts;
      while not(Stack.is_empty todo) do
        check();List.iter add predecessors.(Stack.pop todo)
      done;
      !visited=orbits in
    let liveness=if count then None else
      let home=reaches_everywhere [0] in
      Some(Array.for_all(fun bindings->
        Hashtbl.to_seq_values bindings |> Seq.for_all(fun starts->
          check();if home then starts<>[] else reaches_everywhere starts))enabled) in
    Some {states= !states;transitions= !transitions;deadlocks= !deadlocks;maximum= !maximum;
      maximum_sum= !maximum_sum;liveness;orbits}
  with
  | Deadlock->Some {states=Z.zero;transitions=Z.zero;deadlocks=Z.zero;maximum=Z.zero;maximum_sum=Z.zero;
      liveness=Some false;orbits=0}
  | Exhausted | Model.Unsupported _->None

(* A non-live binding in the exact closure of a reachable marking also
   refutes liveness from the original initial marking. Keep the concrete
   prefix so the seed of the certificate can be reconstructed. *)
let liveness_region ~check ~deadline (model:Model.t) =
  let exception Exhausted in
  let check_region ()=check();if Unix.gettimeofday()>=deadline then raise Exhausted in
  let random=Random.State.make [|32749|] in
  try
    let plans=Simulation.prepare ~check:check_region model in
    let count=Array.length plans in
    let rec sample marking prefix depth =
      check_region ();
      if count=0 || depth>32 then None else
      let exhausted=depth=3 || depth=8 || depth=16 || depth=32 in
      let certificate=if not exhausted then None else
        let until=min deadline (Unix.gettimeofday()+.0.6) in
        match exact_graph ~check ~deadline:until ~count:false ~seed:marking model with
        | Some graph when graph.liveness=Some false->
          Some(`Assoc["kind",`String "reachable_closed_liveness_region";
            "prefix",`List(List.rev prefix);"explored_markings",`Int graph.orbits])
        | _->None in
      match certificate with
      | Some _->certificate
      | None->
        let offset=Random.State.int random count in
        let rec next i =
          if i=count then None else
          let j=(i+offset) mod count in
          match Simulation.first_firing ~check:check_region model plans.(j) marking with
          | None->next(i+1)
          | Some(env,marking)->
            let event=model.events.(j) in
            let step=`Assoc["transition",`String event.id;
              "binding",`List(List.map(fun v->`Int env.(v))event.variables)] in
            sample marking (step::prefix) (depth+1) in
        next 0 in
    sample (Simulation.initial model) [] 0
  with Exhausted | Model.Unsupported _->None
