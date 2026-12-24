module Parser = Colored_pnml.Parser.Make(Xml)
module Model = Colored_pnml.Model
module Simulation = Colored_pnml.Simulation
module Packed = Colored_pnml.Packed

let load ~check path = Parser.parse ~check (Xml.load path)

let initial_unsafe_place ~check path =
  try
    let model=load ~check path in
    Array.find_map(fun (place:Model.place)->
        let tokens=Model.Int_map.fold(fun _ count total->check();Z.add count total)
            place.initial Z.zero in
        if Z.gt tokens Z.one then Some(place.id,tokens) else None)model.places
  with Model.Unsupported _ | Status.Error((Invalid_input | Unsupported),_)->None

exception Probe_expired

let probe_check ~check ~timeout =
  let deadline=Unix.gettimeofday()+.timeout in
  fun ()->check();if Unix.gettimeofday()>=deadline then raise Probe_expired

let aggregate ~check (model:Model.t) initial =
  let arcs terms=List.map(fun (arc:Model.arc)->
    check();
    match Model.fixed_count arc.inscription with
    | Some n->arc.place,n
    | None->raise Probe_expired)terms in
  let places=Array.mapi(fun i (place:Model.place)->
    Petri.Arcs.{id=place.id;initial=Simulation.token_total initial i})model.places in
  let transitions=Array.map(fun (event:Model.event)->
    Petri.Arcs.transition event.id (arcs event.inputs) (arcs event.outputs))model.events in
  Petri.Arcs.{places;transitions}

let place_lookup (model:Model.t) =
  let names=Hashtbl.create (Array.length model.places) in
  Array.iteri(fun i (place:Model.place)->Hashtbl.add names place.id i)model.places;
  fun name->match Hashtbl.find_opt names name with
    | Some i->i
    | None->Status.fail Invalid_input ("unknown place "^name)

let probe_markings ~check ~observe ~finished model initial =
  let exception Finished in
  let visit marking = observe marking;if finished() then raise Finished in
  try
    if finished() then raise Finished;
    visit initial;
    let plans=Simulation.prepare ~check model in
    let seen=Simulation.States.create 64 and queue=Queue.create () in
    let enqueue marking =
      if not(Simulation.States.mem seen marking) then begin
        visit marking;
        if Simulation.States.length seen<512 then begin
          Simulation.States.add seen marking ();
          Queue.add marking queue
        end
      end in
    Simulation.States.add seen initial ();
    Queue.add initial queue;
    while not(Queue.is_empty queue) do
      let marking=Queue.take queue in
      Array.iter(fun plan->
        Simulation.each_projected_firing ~check model plan marking (fun _ next->enqueue next))plans
    done
  with Finished->()

let state_space_maxima ~check ~deadline ~publish config model =
  let check_until until ()=check();if Unix.gettimeofday()>=until then raise Probe_expired in
  let check=check_until deadline in
  try
    let initial=Simulation.initial model in
    let equation=aggregate ~check model initial in
    let aggregate=Petri.{places=Array.map(fun (p:Arcs.place)->{id=p.id;initial=p.initial})equation.places;
      transitions=equation.transitions;metadata=[]} in
    let total=ref (Early_proofs.total_bound ~check aggregate) in
    let place=ref !total in
    let best_total=ref Z.zero and best_place=ref Z.zero in
    let total_done=ref false and place_done=ref false in
    let done_ ()= !total_done && !place_done in
    let observe (marking:Simulation.marking) =
      check();
      let sum=Array.fold_left(fun total bag->Model.Int_map.fold(fun _ n total->
        best_place:=Z.max !best_place n;Z.add total n)bag total)Z.zero marking.bags in
      best_total:=Z.max !best_total sum;
      if not !place_done && !place=Some !best_place then begin
        place_done:=true;publish "max_token_in_place" !best_place
      end;
      if not !total_done && !total=Some !best_total then begin
        total_done:=true;publish "max_token_per_marking" !best_total
      end in
    observe initial;
    let until=min deadline (Unix.gettimeofday()+.2.) in
    (try probe_markings ~check:(check_until until) ~observe ~finished:done_ model initial
     with Probe_expired->());
    if not(done_()) then begin
      let indices=List.init (Array.length aggregate.places) Fun.id in
      let prove per_place best bound done_ =
        if not !done_ then
          match State_equation.threshold_marking ~per_place ~check ~deadline equation indices (Z.succ !best) with
          | Excluded->bound:=Some !best;observe initial
          | _->() in
      prove false best_total total total_done;
      prove true best_place place place_done;
      if not(done_()) then begin
        let reduction=Reduction.analyze ~check aggregate config in
        let bounds=Reduction.bounds reduction in
        if Array.for_all Fun.id (Reduction.certified reduction) then begin
          let cap=Array.fold_left Z.max Z.zero bounds in
          place:=Some(Option.fold ~none:cap ~some:(Z.min cap) !place);
          let cap=Array.fold_left Z.add Z.zero bounds in
          total:=Some(Option.fold ~none:cap ~some:(Z.min cap) !total);
          observe initial
        end
      end
    end
  with Probe_expired | Model.Unsupported _->()

let property_result ~start implementation verdicts =
  `Assoc["implementation",`String implementation;
    "states",`Null;"deadlocks",`Null;"trace",`Null;"nodes",`Null;
    "variables",`Int 0;"reachability_complete",`Bool false;"verdicts",`Assoc verdicts;
    "proof",`Assoc["kind",`String implementation];
    "timings",`Assoc["properties",`Float(Unix.gettimeofday()-.start)]]

let cardinality ~on_answer ~on_absence ~on_witness ~start ~check ~queries model (config:Config.t) =
  let check_probe=probe_check ~check ~timeout:(min 8. (config.timeout*.0.05)) in
  try
    let lookup=place_lookup model in
    let initial=Simulation.initial model in
    let goals=List.filter_map(fun (p:Property.t)->
      Option.map(fun (target,answer)->p.id,target,answer)(Property.cardinality_witness p.formula))queries in
    if goals=[] then None else
    let net=aggregate ~check:check_probe model initial in
    let excluded=List.map(fun (id,target,answer)->
      (id,target,not answer),Colored_invariants.predicate ~check:check_probe lookup true target)goals
      |> State_equation.excluded ~check:check_probe ~timeout:3. net in
    let answers=Hashtbl.create 16 in
    let record id answer =
      let value=`Bool answer in
      Hashtbl.add answers id value;
      on_answer id value in
    List.iter(fun (id,target,answer)->on_absence target;record id answer)excluded;
    let pending=ref(List.filter(fun (id,_,_)->not(Hashtbl.mem answers id))goals) in
    let observe marking =
      let tokens=List.fold_left(fun total name->
        Z.add total (Simulation.token_total marking (lookup name)))Z.zero in
      let integer=Property.eval_integer_with tokens in
      let rec holds = function
        | Property.True->true | False->false
        | Le(a,b)->Z.leq (integer a) (integer b)
        | Neg formula->not(holds formula)
        | And terms->List.for_all holds terms | Or terms->List.exists holds terms
        | _->assert false in
      pending:=List.filter(fun (id,target,answer)->
        if holds target then (on_witness marking;record id answer;false) else true)!pending in
    probe_markings ~check:check_probe ~observe ~finished:(fun ()-> !pending=[]) model initial;
    if Hashtbl.length answers<>List.length queries then None else
    let verdicts=List.map(fun (p:Property.t)->p.id,Hashtbl.find answers p.id)queries in
    Some(property_result ~start "colored_cardinality_state_equation_and_witnesses" verdicts)
  with Probe_expired | Model.Unsupported _ | Status.Error(Unsupported,_)->None

let fireability ~on_answer ~on_witness ~start ~check ~queries model (config:Config.t) =
  let check=probe_check ~check ~timeout:(min 30. (config.timeout*.0.05)) in
  let answers=Hashtbl.create 16 and evidence=ref [] in
  let record id answer proof =
    let value=`Bool answer in
    Hashtbl.replace answers id value;
    on_answer id value;
    evidence:=`Assoc(("id",`String id)::("verdict",value)::proof)::!evidence;
    Progress.write "colored-fireability-witnesses.json" (`List(List.rev !evidence)) in
  try
    let plans=Simulation.prepare ~check model in
    let events=Hashtbl.create (Array.length plans) in
    Array.iteri(fun i (event:Model.event)->Hashtbl.add events event.id i)model.events;
    let event id=match Hashtbl.find_opt events id with
      | Some i->i
      | None->Status.fail Invalid_input ("unknown colored transition "^id) in
    let compile=Property.concrete_predicate_with
      ~tokens:(fun _ _->assert false)
      ~fireable:(fun ids->
        let indices=List.map event ids in
        fun enabled->List.exists enabled indices) in
    let pending=List.filter_map(fun (p:Property.t)->
      match Property.fireability_witness p.formula with
      | None->None
      | Some(target,answer)->Some(p.id,compile target,answer))queries |> ref in
    if Array.length plans<=10 then
      pending:=List.filter(fun (id,holds,answer)->
        let rec possible mask =
          check();
          mask<(1 lsl Array.length plans) &&
          (holds(fun i->mask land (1 lsl i)<>0) || possible (mask+1)) in
        if possible 0 then true else begin
          record id (not answer) ["kind",`String "boolean_fireability_predicate"];
          false
        end)!pending;
    let random=Random.State.make [|38455;913|] in
    let initial=Simulation.initial model in
    let rec walk depth marking firings =
      check();
      let next=Array.map(fun plan->lazy(Simulation.first_firing ~check model plan marking))plans in
      let enabled i=Option.is_some(Lazy.force next.(i)) in
      pending:=List.filter(fun (id,holds,answer)->
        if holds enabled then begin
          on_witness marking;
          record id answer ["kind",`String "colored_firing_trace";"firings",`List(List.rev firings)];
          false
        end else true)!pending;
      if !pending<>[] && depth<400 then begin
        let count=ref 0 and selected=ref None in
        Array.iteri(fun i result->match Lazy.force result with
          | None->()
          | Some firing->
            incr count;
            if Random.State.int random !count=0 then selected:=Some(i,firing))next;
        Option.iter(fun (i,first)->
          let firing=ref first in
          let exception Enough in
          (* Sample more than the first binding to vary identities and
             resource choices while taking only concrete colored steps. *)
          let choices=ref 0 in
          (try Simulation.each_projected_firing ~check model plans.(i) marking (fun env next->
             incr choices;
             if Random.State.int random !choices=0 then firing:=(Array.copy env,next);
             if !choices=8 then raise Enough) with Enough->());
          let env,next= !firing in
          let step=`Assoc["transition",`String model.events.(i).id;
            "binding",`List(Array.to_list(Array.map(fun rank->`Int rank)env))] in
          walk (depth+1) next (step::firings))!selected
      end in
    let sample=ref 0 in
    while !pending<>[] && !sample<256 do
      check();
      walk 0 initial [];
      incr sample
    done;
    if Hashtbl.length answers<>List.length queries then None else
    Some(property_result ~start "colored_fireability_witnesses"
      (List.map(fun (p:Property.t)->p.id,Hashtbl.find answers p.id)queries))
  with Probe_expired | Model.Unsupported _ | Status.Error(Unsupported,_)->None

let upper_bounds ?(on_answer=fun _ _->()) ~start ~check ~properties path (config:Config.t) =
  let check_probe=probe_check ~check ~timeout:(min 5. (config.timeout*.0.05)) in
  try
    let model=load ~check:check_probe path in
    let initial=Simulation.initial model in
    let lookup=place_lookup model in
    let queries=Property.bounds properties |> List.map(fun (id,places)->id,List.map lookup places) in
    let net=aggregate ~check:check_probe model initial in
    let effects=Array.map(fun (tr:Petri.Arcs.transition)->tr.delta)net.transitions in
    let sum get places=List.fold_left(fun count i->Z.add count (get i))Z.zero places in
    let nonincreasing places=Array.for_all(fun delta->
      check_probe();
      Z.sign(sum(fun i->Petri.Arcs.weight i delta)places)<=0)effects in
    let at marking places=sum (Simulation.token_total marking) places in
    let bound places =
      if nonincreasing places then Some(at initial places) else
      let best=ref None in
      Array.iteri(fun i _->
        check_probe();
        if not(List.mem i places) then begin
          let extended=i::places in
          let total=at initial extended in
          if (match !best with None->true | Some previous->Z.lt total previous)
             && nonincreasing extended then best:=Some total
        end)model.places;
      !best in
    let limits=Colored_capacity.global ~check:check_probe net in
    let invariant_bound places =
      List.fold_left(fun bound p ->
        Option.bind bound (fun n->Option.map (Z.add n) limits.(p)))(Some Z.zero)places in
    let smaller left right=match left,right with
      | None,value | value,None->value | Some left,Some right->Some(Z.min left right) in
    let answers=Hashtbl.create 16 in
    let pending=List.map(fun (id,places)->
      id,places,ref(smaller (bound places) (invariant_bound places)),ref Z.zero)queries in
    let record id maximum =
      let answer=`String(Z.to_string maximum) in
      Hashtbl.add answers id answer;
      on_answer id maximum;
      Progress.verdict (id,answer) in
    let observe marking =
      List.iter(fun (id,places,cap,maximum)->
        if not(Hashtbl.mem answers id) then begin
          maximum:=Z.max !maximum (at marking places);
          if Option.fold ~none:false ~some:(Z.equal !maximum) !cap then record id !maximum
        end)pending in
    let search=probe_check ~check:check_probe ~timeout:(min 2. (config.timeout*.0.02)) in
    (try probe_markings ~check:search ~observe
       ~finished:(fun ()->Hashtbl.length answers=List.length pending) model initial
     with Probe_expired->());
    let goals=List.filter_map(fun (id,places,_,maximum)->
      if Hashtbl.mem answers id then None else
      let open State_equation in
      let total=match List.map place_name places with
        | []->"0" | [name]->name | names->application "+" names in
      Some((id,!maximum),application ">=" [total;number(Z.succ !maximum)]))pending in
    State_equation.excluded ~check:check_probe ~timeout:2. net goals
    |> List.iter(fun (id,maximum)->record id maximum);
    if Hashtbl.length answers<List.length queries then begin
      let timeout=min 90. (config.timeout*.0.12) in
      let deadline=Unix.gettimeofday()+.timeout in
      let progress=Progress.create ~started:start () in
      let evidence=ref [] and seeds=ref [] in
      let witness ?(proof=[]) id places maximum marking path =
        evidence:=`Assoc["id",`String id;"maximum",`String(Z.to_string maximum);
          "firings",Colored_upper_witness.to_json model path;"proof",`Assoc proof]::!evidence;
        Progress.write "colored-upper-witnesses.json" (`List(List.rev !evidence));
        (match places with
         | [place]->seeds:=(place,maximum,marking,path)::!seeds
         | _->());
        record id maximum in
      let open_queries ()=List.filter(fun (id,_,_,_)->not(Hashtbl.mem answers id))pending in
      List.iter(fun (id,places,cap,maximum)->
        if not(Hashtbl.mem answers id) then
          match !cap with
          | Some target when Z.gt target !maximum ->
            let now=Unix.gettimeofday() in
            let share=min deadline (now+.min 4. (timeout*.0.10)) in
            progress ~details:["goal",`String id;"target",`String(Z.to_string target)]
              "properties" (Some "colored_upper_bound_increase");
            (match Colored_upper_witness.increase ~check ~deadline:share model net initial ~places ~target with
             | Some(marking,path)->
               maximum:=Z.max !maximum (at marking places);
               if Z.equal (at marking places) target then witness id places target marking path
             | None->())
          | _->())(open_queries ());
      let remaining=open_queries () in
      if remaining<>[] then begin
        progress ~details:["remaining",`Int(List.length remaining)]
          "properties" (Some "colored_upper_bound_aggregate_witnesses");
        let names=Array.map(fun (p:Model.place)->p.id)model.places in
        let goals=List.map(fun (id,places,_,_)->id,List.map(Array.get names)places)remaining in
        let remaining_time=max 0. (deadline-.Unix.gettimeofday()) in
        Colored_upper_witness.run ~check ~timeout:(remaining_time*.0.70) config model net goals
          ~observe:(fun id ceiling concrete->
            let _,places,cap,maximum=List.find(fun (candidate,_,_,_)->candidate=id)remaining in
            cap:=smaller !cap (Some ceiling);
            match concrete with
            | Some(marking,path) when Z.equal (at marking places) ceiling ->
              witness id places ceiling marking path
            | _ when Z.equal !maximum ceiling -> record id ceiling
            | _->())
      end;
      let reuse (anchor,ceiling,marking,prefix) =
        let targets=open_queries () |> List.filter_map(function
          | id,[place],_,maximum when Z.leq !maximum ceiling && place<>anchor -> Some(id,place)
          | _->None) in
        let attempt targets =
          let pool=List.sort_uniq Int.compare (anchor::List.map snd targets) in
          let timeout=min 1. (deadline-.Unix.gettimeofday()) in
          if targets<>[] && timeout>0.
             && Colored_upper_witness.common_ceiling ~check ~timeout net pool ceiling then begin
            let enabled_gain marking place =
              Array.exists(fun event->
                Z.sign(Petri.delta event place)>0
                && Z.equal (Colored_upper_witness.sum_delta pool event) Z.zero
                && List.for_all(fun (p,n)->Z.geq (Simulation.token_total marking p) n)event.Petri.Arcs.pre)
                net.transitions in
            let rec finish (marking,prefix) targets =
              let targets=List.filter(fun (id,_)->not(Hashtbl.mem answers id))targets in
              let targets=List.stable_sort(fun (_,a) (_,b)->
                Bool.compare (enabled_gain marking b) (enabled_gain marking a))targets in
              match targets with
              | []->()
              | (id,place)::rest->
                if Unix.gettimeofday()<deadline then begin
                  progress ~details:["goal",`String id;"target",`String(Z.to_string ceiling);
                    "prefix_firings",`Int(List.length prefix)]
                    "properties" (Some "colored_upper_bound_reuse_witness");
                  let now=Unix.gettimeofday() in
                  let share=now+.(deadline-.now)/.float(List.length rest+1) in
                  match Colored_upper_witness.extend ~check ~deadline:share model net config
                      ~pool ~ceiling ~initial:marking ~prefix ~target:place with
                  | Some(next,path) when Z.equal (Simulation.token_total next place) ceiling ->
                    let proof=["reused_prefix_firings",`Int(List.length prefix);
                      "inductive_pool",`List(List.map(fun p->`String model.places.(p).id)pool)] in
                    witness ~proof id [place] ceiling next path;
                    finish (next,path) rest
                  | _->finish (marking,prefix) rest
                end in
            finish (marking,prefix) targets;
            true
          end else false in
        if not(attempt targets) && List.length targets>1 then
          List.iter(fun target->ignore(attempt [target]))targets in
      if Hashtbl.length answers<List.length queries then
        List.stable_sort(fun (_,a,_,_) (_,b,_,_)->Z.compare b a)!seeds
        |> List.iter(fun seed->if Unix.gettimeofday()<deadline then reuse seed)
    end;
    if Hashtbl.length answers<>List.length queries || queries=[] then None else
    let verdicts=List.map(fun (id,_)->id,Hashtbl.find answers id)queries in
    Some(property_result ~start "colored_upper_bound_witnesses" verdicts)
  with Probe_expired | Model.Unsupported _ | Status.Error(Unsupported,_)->None

type direct =
  | Functional of Model.t * (int * int) list
  | Stable of string * Z.t
  | Packed of Model.t * Packed.layout

let direct ~check path (config:Config.t) =
  if not config.auto_strat || config.diagnostics || config.bounds<>"certified"
     || not(List.mem config.exam ["StateSpace";"StableMarking"]) then None else
  try
    let model=load ~check path in
    if config.exam="StableMarking" then begin
      let initial=Simulation.initial model in
      Array.find_mapi(fun index (p:Model.place)->
          check();
          if Model.conserves_place model index then Some(Stable(p.id,Simulation.token_total initial index))
          else None)model.places
    end else
      let coordinates=Simulation.functional_coordinates ~check model in
      if coordinates<>[] && List.length coordinates=Array.length model.places then Some(Functional(model,coordinates))
      else Option.map(fun layout->Packed(model,layout))(Packed.detect ~check model)
  with Model.Unsupported _ | Status.Error((Invalid_input | Unsupported),_)->None

let expansion_estimate (model:Model.t) =
  let places=Array.fold_left(fun total (place:Model.place)->
    Z.add total (Z.of_int place.sort.size))Z.zero model.places in
  let bindings=Array.fold_left(fun total (event:Model.event)->
    let count=List.fold_left(fun product variable->
      Z.mul product (Z.of_int model.variables.(variable).Model.size))Z.one event.variables in
    Z.add total count)Z.zero model.events in
  `Assoc["unfolded_place_upper_bound",`String(Z.to_string places);
    "transition_binding_upper_bound",`String(Z.to_string bindings);
    "transition_templates",`Int(Array.length model.events)]

let choice config direct =
  let model=match direct with Functional(model,_) | Packed(model,_) ->Some model | Stable _->None in
  let symbolic=match direct with
    | Functional(model,coordinates)->Colored_functional_symbolic.eligible model coordinates
    | _->false in
  let reason,config=match direct with
    | Functional _ when symbolic->"colored_symbolic_functional_state_space",config
    | Functional _->"colored_functional_coordinates",config
    | Stable _->"colored_conserved_total",config
    | Packed _->"colored_conserved_groups",{config with Config.strategy="explicit"} in
  let variables=match direct,symbolic with
    | Functional(model,_),true->(match model.places.(0).sort.domain with
        | Product dimensions->let n=dimensions.(0).size in
          `Int(2*n*Z.numbits(Z.of_int(dimensions.(1).size-1)))
        | _->`Null)
    | _->`Null in
  `Assoc["reason",`String reason;"implementation",`String(if symbolic then "colored_functional_robdd" else "colored_pnml");
         "variables",variables;"options",Config.to_json config;
         "expansion_estimate",Option.fold ~none:`Null ~some:expansion_estimate model]

let proof = function
  | Stable(id,count)->`Assoc["kind",`String "colored_conserved_total";
                           "place",`String id;"tokens",`String(Z.to_string count)]
  | Functional(model,coordinates)->`Assoc["kind",`String "colored_functional_coordinates";
       "coordinates",`List(List.map(fun (p,field)->
           `Assoc["place",`String model.places.(p).id;"field",`Int field])coordinates)]
  | Packed(model,layout)->
    let group (group:Packed.group) =
      let capacities=Model.Int_map.fold(fun _ (bucket:Packed.bucket) counts->
          Model.Int_map.update bucket.count (fun n->Some(1+Option.value ~default:0 n))counts)
          group.buckets Model.Int_map.empty in
      `Assoc["key",`String group.key.name;"bits",`Int group.bits;"bits_per_token",`Int group.width;
             "keys",`Int(Model.Int_map.cardinal group.buckets);
             "token_counts",`List(List.map(fun (tokens,keys)->
                 `Assoc["keys",`Int keys;"tokens_per_key",`Int tokens])
               (Model.Int_map.bindings capacities));
             "places",`List(Array.to_list(Array.map(fun (member:Packed.member)->
                 `Assoc["id",`String model.places.(member.place).id;
                        "field",(match member.coordinate.field with None->`Null | Some i->`Int i)])group.members))] in
    `Assoc["kind",`String "colored_conserved_groups";"packed_bits",`Int layout.bits;
           "dense_colors",`String(Z.to_string layout.dense_colors);
           "groups",`List(List.map group layout.groups);
           "residual_places",`List(Array.to_list(Array.map(fun p->`String model.places.(p).id)layout.residual))]

let run_direct ~start ~check config direct =
  let selection=choice config direct in
  Progress.write "auto-strategy-history.json" (`List[selection]);
  let details=["auto_strategy",selection;"proof",proof direct;
    "preprocessing",Option.fold ~none:`Null ~some:expansion_estimate
      (match direct with Functional(model,_) | Packed(model,_)->Some model | Stable _->None)] in
  let progress=Progress.create ~started:start () in
  let prepared=Unix.gettimeofday() in
  let decision_nodes=ref `Null and symbolic_details=ref [] in
  let states,deadlocks,verdicts,complete=match direct with
    | Stable _->
      progress ~details "properties" (Some "colored_conserved_total");
      `Null,`Null,["StableMarking",`Bool true],false
    | (Functional(model,_) | Packed(model,_)) as plan->
      let coordinates=match plan with Functional(_,coordinates)->Some coordinates | _->None in
      let symbolic=Option.fold ~none:false ~some:(Colored_functional_symbolic.eligible model)coordinates in
      let step=match plan,symbolic with
        | Functional _,true->"colored_symbolic_functional_state_space"
        | Functional _,false->"colored_functional_state_space"
        | Packed _,_->"colored_packed_state_space"
        | Stable _,_->assert false in
      progress ~details "solve" (Some step);
      let states,deadlocks=match plan,symbolic with
        | Functional(model,coordinates),true->
          let symbolic_fields round=("symbolic_rounds",`Int round)::Colored_functional_symbolic.native_details () in
          let checkpoint round=progress ~details:(symbolic_fields round @ details) "solve" (Some step) in
          (match Colored_functional_symbolic.state_space ~workers:config.workers ~check
              ~memory:(Config.memory_bytes config.Config.memory / 4 * 3) ~progress:checkpoint model coordinates with
           | Some(count,rounds,nodes)->
             decision_nodes:=`Int nodes;
             symbolic_details:=symbolic_fields rounds;
             progress ~details:(("decision_nodes",`Int nodes)::(!symbolic_details @ details))
               "count_exact" (Some "colored_functional_robdd_count");
             `String(Z.to_string count),`String "0"
           | None->Status.fail Unsupported "colored symbolic eligibility changed during compilation")
        | Functional(model,coordinates),false->
          let checkpoint n=progress ~details:(("stored_markings",`Int n)::details) "solve" (Some step) in
          let states,deadlocks=Simulation.functional_state_space ~check
              ~memory:(Config.memory_bytes config.Config.memory) ~progress:checkpoint model coordinates in
          `String(string_of_int states),`String(string_of_int deadlocks)
        | Packed(model,layout),_->
          let checkpoint n=progress ~details:(("stored_markings",`Int n)::details) "solve" (Some step) in
          let states,deadlocks=Packed.state_space ~check ~memory:(Config.memory_bytes config.Config.memory)
              ~progress:checkpoint model layout in
          `String(string_of_int states),`String(string_of_int deadlocks)
        | Stable _,_->assert false in
      states,deadlocks,[],true in
  check();
  let symbolic=match direct with
    | Functional(model,coordinates)->Colored_functional_symbolic.eligible model coordinates
    | _->false in
  let selected_variables=match selection with
    | `Assoc fields->Option.value ~default:`Null(List.assoc_opt "variables" fields)
    | _->`Null in
  `Assoc(details @ !symbolic_details @ [
      "implementation",`String(if symbolic then "colored_functional_robdd" else "colored_pnml");
      "states",states;"deadlocks",deadlocks;
      "reachability_complete",`Bool complete;"variables",selected_variables;"nodes",!decision_nodes;"trace",`Null;
      "verdicts",`Assoc verdicts;"bound_history",`List[];"auto_strategy_history",`List[selection];
      "timings",`Assoc["prepare",`Float(prepared-.start);"solve",`Float(Unix.gettimeofday()-.prepared)]])
