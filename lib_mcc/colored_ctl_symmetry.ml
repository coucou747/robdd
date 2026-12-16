open Colored_pnml
open Model

exception Budget

let rec contains sort field =
  sort.name=field.name ||
  match field.domain with Product fields->Array.exists (contains sort) fields | _->false

let rec rename_rank sort rename field rank =
  if field.name=sort.name then rename.(rank)
  else match field.domain with
  | Product fields when contains sort field->
    let values=decode fields rank in
    Array.fold_left (fun (i,code) field->i+1,code*field.size+
      rename_rank sort rename field values.(i)) (0,0) fields |> snd
  | _->rank

let rename_bag sort rename field =
  Int_map.fold(fun rank value->Int_map.add (rename_rank sort rename field rank) value)

let certify_swap ~check model sort a b =
  let rename=Array.init sort.size Fun.id in
  rename.(a)<-b;rename.(b)<-a;
  let exception Rejected in
  let rec expression map expr =
    let value=match expr.value with
      | Constant rank->Constant(rename_rank sort map expr.sort rank)
      | Subset ranks->Subset(List.map (rename_rank sort map expr.sort) ranks |> List.sort compare)
      | Tuple fields->Tuple(Array.map (expression map)fields)
      | Alternatives xs->Alternatives(List.map(expression map)xs |> List.sort compare)
      | Shift _ when contains sort expr.sort->raise Rejected
      | Shift(arg,offset)->Shift(expression map arg,offset)
      | (Variable _ | All) as value->value in
    {expr with value} in
  let rec inscription map = function
    | Number(n,value)->Number(n,expression map value)
    | Add xs->Add(List.map(inscription map)xs |> List.sort compare)
    | Subtract(l,rs)->Subtract(inscription map l,List.map(inscription map)rs |> List.sort compare) in
  let rec guard map = function
    | True->True
    | And xs->And(List.map(guard map)xs |> List.sort compare)
    | Or xs->Or(List.map(guard map)xs |> List.sort compare)
    | Compare((Eq | Ne) as op,left,right)->
      if (contains sort left.sort || contains sort right.sort) && left.sort<>right.sort then raise Rejected;
      let a=expression map left and b=expression map right in
      if compare a b<=0 then Compare(op,a,b) else Compare(op,b,a)
    | Compare(op,left,right)->
      if contains sort left.sort || contains sort right.sort then raise Rejected;
      Compare(op,expression map left,expression map right) in
  let identity=Array.init sort.size Fun.id in
  try
    Array.for_all(fun (p:place)->check();
      Int_map.equal Z.equal p.initial (rename_bag sort rename p.sort p.initial Int_map.empty))model.places
    && Array.for_all(fun (event:event)->check();
      guard identity event.guard=guard rename event.guard &&
      List.for_all(fun arc->inscription identity arc.inscription=inscription rename arc.inscription)
        (event.inputs@event.outputs))model.events
  with Rejected->false

let normalizer ~check (model:t) =
  let candidates=Array.to_list model.variables
    |> List.filter(fun sort->sort.size>1 && sort.size<=16 &&
      match sort.domain with Enumeration _->true | _->false)
    |> List.sort_uniq(fun a b->String.compare a.name b.name)
    |> List.sort(fun a b->Int.compare b.size a.size) in
  List.find_map(fun sort->
    let representatives=Array.init sort.size Fun.id in
    for a=0 to sort.size-1 do
      for b=a+1 to sort.size-1 do
        let current=representatives.(b) and target=representatives.(a) in
        if current<>target && certify_swap ~check model sort a b then
          Array.iteri(fun i c->if c=current then representatives.(i)<-target)representatives
      done
    done;
    let colors=List.init sort.size Fun.id in
    let group=List.fold_left(fun best r->
      let members=List.filter(fun n->representatives.(n)=r)colors in
      if List.length members>List.length best then members else best)[]colors in
    if List.length group<2 then None else
    let fixed=List.filter(fun n->not(List.mem n group))colors in
    let original=Array.of_list(fixed@group) and reordered=Array.make sort.size 0 in
    Array.iteri(fun i k->reordered.(k)<-i)original;
    let unary=ref [] and pairs=ref [] and count=ref 0 in
    let layers=Hashtbl.create 32 in
    let projection=Array.mapi(fun place (p:place)->
      if not(contains sort p.sort) then [||] else begin
        check();
        if p.sort.size>4096 then raise Budget;
        let fields=match p.sort.domain with Product fields->fields | _->[|p.sort|] in
        if Array.exists(fun field->field.name<>sort.name && contains sort field)fields then raise Budget;
        Array.init p.sort.size (fun rank->
          let selected=ref [] and others=ref [] in
          Array.iteri(fun i color->
            if fields.(i).name=sort.name then selected:=reordered.(color)::!selected
            else others:=color::!others)(decode fields rank);
          let destinations,rank=match !selected with
            | [one]->unary,one | [b;a]->pairs,a*sort.size+b | _->raise Budget in
          let key=place,!others in
          let layer=match Hashtbl.find_opt layers key with
            | Some layer->layer
            | None->
              let layer= !count in incr count;
              destinations:=layer::!destinations;Hashtbl.add layers key layer;layer in
          layer,rank)
      end)model.places in
    let layout=Colored_liveness.{sort;size=sort.size;unary_places=Array.of_list(List.rev !unary);
      pair_places=Array.of_list(List.rev !pairs);place_fields=[||]} in
    Some(fun (marking:Simulation.marking)->
      let view=Array.make !count Int_map.empty in
      Array.iteri(fun i bag->if projection.(i)<>[||] then Int_map.iter(fun rank n->
        let layer,rank=projection.(i).(rank) in
        view.(layer)<-Int_map.add rank n view.(layer))bag)marking.bags;
      let order=Colored_liveness.canonical_order ~check ~fixed_count:(List.length fixed)
        layout (Simulation.of_bags view) in
      let rename=Array.make sort.size 0 in
      Array.iteri(fun i k->rename.(original.(k))<-original.(i))order;
      Simulation.of_bags (Array.mapi(fun i bag->
        rename_bag sort rename model.places.(i).sort bag Int_map.empty)marking.bags)))candidates

let prove ~check ~deadline (model:t) queries publish =
  let check_until until ()=check();if Unix.gettimeofday()>=until then raise Budget in
  let check=check_until deadline in
  try
    let normalize=normalizer ~check model in
    Option.iter(fun normalize->
      let plans=Simulation.prepare ~check model in
      let limit=max 1 (min 4096 (262_144 / max 1 (Array.length model.places))) in
      let initial=Simulation.initial model in
      let markings=Array.make limit initial and complete=Array.make limit false
      and successors=Array.make limit [] in
      let enabled=Array.init limit(fun _->Int_set.empty) in
      let seen=Simulation.States.create 128 and pending=Queue.create () in
      let add marking =
        let key=normalize marking in
        match Simulation.States.find_opt seen key with
        | Some i->Some i
        | None->
          let i=Simulation.States.length seen in
          if i=limit then None else begin
            markings.(i)<-marking;Simulation.States.add seen key i;Queue.add i pending;Some i
          end in
      ignore(add initial);
      let until=Unix.gettimeofday()+.(deadline-.Unix.gettimeofday())*.0.7 in
      let edge_count=ref 0 in
      (try while not(Queue.is_empty pending) do
        let i=Queue.take pending and closed=ref true in
        Array.iteri(fun event plan->
          check_until until ();
          Simulation.each_projected_firing ~check:(check_until until) model plan markings.(i) (fun _ next->
            incr edge_count;if !edge_count>150_000 then raise Budget;
            enabled.(i)<-Int_set.add event enabled.(i);
            match add next with
            | Some target->successors.(i)<-target::successors.(i)
            | None->closed:=false))plans;
        complete.(i)<- !closed;
        successors.(i)<-List.sort_uniq Int.compare successors.(i)
      done with Budget->());
      let n=Simulation.States.length seen in
      let events=Hashtbl.create (Array.length model.events) in
      Array.iteri(fun i (event:event)->Hashtbl.add events event.id i)model.events;
      let place=Colored_input.place_lookup model in
      let atom i = function
        | Property.Fireable ids->
          let enabled_now=List.exists(fun name->Int_set.mem (Hashtbl.find events name) enabled.(i))ids in
          if enabled_now || complete.(i) then Some enabled_now else None
        | Property.Le(a,b)->
          let tokens ids=List.fold_left(fun total id->
            Z.add total (Simulation.token_total markings.(i) (place id)))Z.zero ids in
          Some(Z.leq (Property.eval_integer_with tokens a) (Property.eval_integer_with tokens b))
        | Property.Deadlock->
          if not(Int_set.is_empty enabled.(i)) then Some false
          else if complete.(i) then Some true else None
        | _->invalid_arg "colored CTL atom" in
      let decide=Explicit_ctl.make_prefix ~check ~successors:(Array.sub successors 0 n)
        ~complete:(Array.sub complete 0 n) ~atom in
      List.iter(fun (p:Property.t)->Option.iter(fun answer->publish p.id answer n)(decide p.formula))queries
    )normalize
  with Budget | Colored_liveness.Exploration_limit | Model.Unsupported _->()
