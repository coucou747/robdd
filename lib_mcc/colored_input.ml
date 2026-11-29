module Parser = Colored_pnml.Parser.Make(Xml)
module Model = Colored_pnml.Model
module Simulation = Colored_pnml.Simulation

let load ~check path = Parser.parse ~check (Xml.load path)

type direct =
  | Functional of Model.t * (int * int) list
  | Stable of string * Z.t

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
      else None
  with Model.Unsupported _ | Status.Error((Invalid_input | Unsupported),_)->None

let choice config direct =
  let reason=match direct with Functional _->"colored_functional_coordinates" | Stable _->"colored_conserved_total" in
  `Assoc["reason",`String reason;"implementation",`String "colored_pnml";
         "variables",`Null;"options",Config.to_json config]

let proof = function
  | Stable(id,count)->`Assoc["kind",`String "colored_conserved_total";
                           "place",`String id;"tokens",`String(Z.to_string count)]
  | Functional(model,coordinates)->`Assoc["kind",`String "colored_functional_coordinates";
       "coordinates",`List(List.map(fun (p,field)->
           `Assoc["place",`String model.places.(p).id;"field",`Int field])coordinates)]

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
    | Functional(model,_)->
      progress ~details "solve" (Some "colored_functional_state_space");
      let checkpoint n=progress ~details:(("stored_markings",`Int n)::details)
          "solve" (Some "colored_functional_state_space") in
      let states,deadlocks=Simulation.state_space ~check ~memory:(Config.memory_bytes config.Config.memory)
          ~progress:checkpoint model in
      `String(string_of_int states),`String(string_of_int deadlocks),[],true in
  check();
  `Assoc(details @ [
      "implementation",`String "colored_pnml";"states",states;"deadlocks",deadlocks;
      "reachability_complete",`Bool complete;"variables",`Null;"nodes",`Null;"trace",`Null;
      "verdicts",`Assoc verdicts;"bound_history",`List[];"auto_strategy_history",`List[selection];
      "timings",`Assoc["prepare",`Float(prepared-.start);"solve",`Float(Unix.gettimeofday()-.prepared)]])
