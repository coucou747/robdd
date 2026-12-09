module M = Colored_pnml.Model

exception Shape_mismatch
let require condition = if not condition then raise Shape_mismatch

let prove_reset_pairs ~check ~timeout (model:M.t) =
  let module S=Colored_pnml.Simulation in
  let deadline=Unix.gettimeofday()+.timeout in
  let check ()=check();if Unix.gettimeofday()>=deadline then raise Shape_mismatch in
  let count=Array.length model.places in
  let destination=Array.init count Fun.id and source=Array.init count Fun.id in
  let reset_source (event:M.event) =
    match event.guard,event.variables,event.inputs,event.outputs with
    | M.True,[v],[{place=from;inscription=M.Number(a,{value=M.Variable x;_})}],
        [{place=towards;inscription=M.Number(b,{value=M.Variable y;_})}]
        when from<>towards && x=v && y=v && Z.equal a Z.one && Z.equal b Z.one
          && M.Int_map.is_empty model.places.(from).initial
          && not(M.Int_map.is_empty model.places.(towards).initial)
          && model.places.(from).sort=model.variables.(v)
          && model.places.(towards).sort=model.variables.(v)->
      require((destination.(from)=from || destination.(from)=towards) &&
              (source.(towards)=towards || source.(towards)=from));
      destination.(from)<-towards;
      source.(towards)<-from;
      Some from
    | _->None in
  let rec terms group acc = function
    | M.Add elements->List.fold_left (terms group) acc elements
    | inscription->(group,inscription)::acc in
  let totals arcs=List.fold_left(fun acc (arc:M.arc)->
    check();terms destination.(arc.place) acc arc.inscription)[] arcs |> List.sort compare in
  try
    let resets=Array.map(fun event->check();reset_source event)model.events in
    require(Array.exists Option.is_some resets);
    Array.iter(fun (event:M.event)->require(totals event.inputs=totals event.outputs))model.events;
    let initial=S.initial model in
    let plans=S.prepare ~check model in
    let enabled_resets=Array.make count None in
    let seeds=Array.to_list(Array.mapi(fun i plan->
      check();
      match resets.(i) with
      | Some _->None
      | None->
        let event=plan.S.event in
        let env,next=match S.first_firing ~check model plan initial with
          | Some witness->witness
          | None->raise Shape_mismatch in
        Array.iteri(fun p target->
          if target<>p && not(M.Int_map.is_empty next.bags.(p)) then
            enabled_resets.(p)<-Some event.id)destination;
        Some(`Assoc["transition",`String event.id;"binding",`List(List.map(fun v->
          `List[`Int v;`Int env.(v)])event.variables)]))plans) |> List.filter_map Fun.id in
    let reset_witnesses=Array.to_list(Array.mapi(fun i reset->
      Option.map(fun p->
        match enabled_resets.(p) with
        | None->raise Shape_mismatch
        | Some seed->`Assoc["transition",`String model.events.(i).id;"after",`String seed])reset
      )resets) |> List.filter_map Fun.id in
    (* Each pair conserves its multiset of colors. The reset firings empty
       its initially empty side, restoring the initial marking. Thus every
       reachable marking can reach each transition's enabling witness. *)
    let pairs=Array.to_list(Array.mapi(fun p target->
      if p=target then None else
      Some(`List[`String model.places.(p).id;`String model.places.(target).id]))destination)
      |> List.filter_map Fun.id in
    Some(`Assoc["kind",`String "colored_reset_pairs_return_to_initial";
      "pairs",`List pairs;"initial_firings",`List seeds;"reset_witnesses",`List reset_witnesses])
  with Shape_mismatch->None

let prove ~check (model:M.t) =
  let full (place:M.place) =
    M.Int_map.cardinal place.initial=place.sort.size &&
    M.Int_map.for_all(fun _ weight->Z.equal weight Z.one)place.initial in
  let empty (place:M.place) = M.Int_map.is_empty place.initial in
  let find predicate =
    match Array.find_index predicate model.places with
    | Some index->index
    | None->raise Shape_mismatch in
  let sort index = model.places.(index).sort in
  let rec variables (expression:M.expression) =
    match expression.value with
    | M.Variable variable->[variable]
    | M.Tuple terms->Array.to_list terms |> List.concat_map variables
    | _->raise Shape_mismatch in
  let rec inscription place = function
    | M.Number(weight,expression) ->
      require(Z.sign weight>0 && Z.fits_int weight);
      [place,variables expression,Z.to_int weight]
    | M.Add terms->List.concat_map (inscription place) terms
    | M.Subtract _->raise Shape_mismatch in
  let arcs terms=List.concat_map(fun (arc:M.arc)->inscription arc.place arc.inscription)terms
    |> List.sort compare in
  try
    require(Array.length model.places=5);
    let pairs=find(fun place->empty place && match place.sort.domain with M.Product [|_;_|]->true | _->false) in
    let process_sort,resource_sort=match (sort pairs).domain with
      | M.Product [|p;r|]->p,r
      | _->raise Shape_mismatch in
    require(process_sort<>resource_sort && process_sort.size>0);
    let ready=find(fun place->place.sort=process_sort && full place)
    and free=find(fun place->place.sort=resource_sort && full place) in
    let counters=List.init (Array.length model.places) Fun.id |> List.filter(fun i->
      sort i=process_sort && empty model.places.(i)) in
    let recognize held released =
      try
        let classify (event:M.event) =
          check();
          require(event.guard=M.True);
          let process,resources=List.partition(fun i->model.variables.(i)=process_sort)event.variables in
          let p=match process with [p]->p | _->raise Shape_mismatch in
          require(List.for_all(fun i->model.variables.(i)=resource_sort)resources);
          let count=List.length resources in
          let before=arcs event.inputs and after=arcs event.outputs in
          let same terms expected = terms=List.sort compare expected in
          let available=List.map(fun r->free,[r],1)resources
          and assigned=List.map(fun r->pairs,[p;r],1)resources in
          if count=0 then match before,after with
            | [place,[q],capacity],[target,[q'],1]
                when place=released && target=ready && q=p && q'=p->`Exit capacity
            | _->raise Shape_mismatch
          else if same before ((ready,[p],1)::available) then
            let bookkeeping=List.filter(fun (place,_,_)->place=released)after in
            let remaining=match bookkeeping with
              | []->0
              | [_,[q],n] when q=p->n
              | _->raise Shape_mismatch in
            require(same after ((held,[p],count)::assigned @ bookkeeping));
            `Enter(count,remaining)
          else begin
            require(same before ((held,[p],count)::assigned) &&
                    same after ((released,[p],count)::available));
            `Release count
          end in
        let events=Array.to_list(Array.map classify model.events) in
        let exits=List.filter_map(function `Exit n->Some n | _->None)events in
        let enters=List.filter_map(function `Enter(k,n)->Some(k,n) | _->None)events in
        let releases=List.filter_map(function `Release k->Some k | _->None)events in
        let capacity=match exits with [n]->n | _->raise Shape_mismatch in
        let largest_entry=List.fold_left(fun n (k,_)->max n k)0 enters in
        require(List.for_all(fun (k,n)->k<=capacity && n=capacity-k)enters);
        require(largest_entry<=resource_sort.size && List.mem 1 releases &&
          List.for_all(fun k->k<=largest_entry)releases);
        (* Unit releases empty each process's holdings. Its released count
           then equals capacity, so it exits and the initial state can be
           restored. From that state an entry with distinct resources, or
           such an entry followed by releases, enables every event template. *)
        Some(`Assoc["kind",`String "colored_resource_return_to_initial";
          "processes",`Int process_sort.size;"resources",`Int resource_sort.size;
          "capacity",`Int capacity;"transition_templates",`Int(Array.length model.events)])
      with Shape_mismatch->None in
    match counters with
    | [a;b]->(match recognize a b with Some _ as result->result | None->recognize b a)
    | _->None
  with Shape_mismatch->None
