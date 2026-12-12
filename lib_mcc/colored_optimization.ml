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
let rotation ~check (model:Model.t) =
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
      let origin=List.find_map(fun (i,s)->
        let bag=marking.bags.(i) in
        match Int_map.choose_opt bag with
        | Some(rank,_) when Int_map.cardinal bag=1->origin sort.name s rank
        | _->None)indices in
      match origin with
      | None | Some 0->marking
      | Some color->
        let bags=Array.copy marking.bags in
        List.iter(fun (i,_)->bags.(i)<-rename (sort.size-color) model.places.(i) bags.(i))indices;
        Simulation.of_bags bags))colors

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
    List.iter(fun (p:Property.t)->
      Option.iter(fun (goal,answer)->
        let scope=List.sort_uniq Int.compare (components [] goal) in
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
    ~symmetry:(rotation ~check) ~split original);
  let remaining=current () in
  let names table=Hashtbl.to_seq_keys table |> List.of_seq |> List.sort String.compare in
  {remaining;answers;dead_events=names dead;empty_places=names empty}
