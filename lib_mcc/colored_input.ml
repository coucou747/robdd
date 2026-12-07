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
          let symbolic_fields round=("symbolic_rounds",`Int round)::Colored_functional_symbolic.table_details () in
          let checkpoint round=progress ~details:(symbolic_fields round @ details) "solve" (Some step) in
          (match Colored_functional_symbolic.state_space ~check
              ~memory:(Config.memory_bytes config.Config.memory) ~progress:checkpoint model coordinates with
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
