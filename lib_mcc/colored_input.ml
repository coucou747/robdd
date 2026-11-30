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

let choice config direct =
  let reason,config=match direct with
    | Functional _->"colored_functional_coordinates",config
    | Stable _->"colored_conserved_total",config
    | Packed _->"colored_conserved_groups",{config with Config.strategy="explicit"} in
  `Assoc["reason",`String reason;"implementation",`String "colored_pnml";
         "variables",`Null;"options",Config.to_json config]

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
  let details=["auto_strategy",selection;"proof",proof direct] in
  let progress=Progress.create ~started:start () in
  let prepared=Unix.gettimeofday() in
  let states,deadlocks,verdicts,complete=match direct with
    | Stable _->
      progress ~details "properties" (Some "colored_conserved_total");
      `Null,`Null,["StableMarking",`Bool true],false
    | (Functional(model,_) | Packed(model,_)) as plan->
      let step,explore=match plan with
        | Packed(_,layout)->"colored_packed_state_space",
          (fun ~check ~memory ~progress model->Packed.state_space ~check ~memory ~progress model layout)
        | _->"colored_functional_state_space",Simulation.state_space in
      progress ~details "solve" (Some step);
      let checkpoint n=progress ~details:(("stored_markings",`Int n)::details)
          "solve" (Some step) in
      let states,deadlocks=explore ~check ~memory:(Config.memory_bytes config.Config.memory)
          ~progress:checkpoint model in
      `String(string_of_int states),`String(string_of_int deadlocks),[],true in
  check();
  `Assoc(details @ [
      "implementation",`String "colored_pnml";"states",states;"deadlocks",deadlocks;
      "reachability_complete",`Bool complete;"variables",`Null;"nodes",`Null;"trace",`Null;
      "verdicts",`Assoc verdicts;"bound_history",`List[];"auto_strategy_history",`List[selection];
      "timings",`Assoc["prepare",`Float(prepared-.start);"solve",`Float(Unix.gettimeofday()-.prepared)]])
