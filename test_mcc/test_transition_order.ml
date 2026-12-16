open Lib_mcc

let () =
 let keys=[|"a";"b";"c";"d"|] in
 let supports=[|[|0;2|];[|0;2|];[|1;3|];[|1;3|]|] in
 let order,report=Transition_order.order ~keys ~supports () in
 assert(report.final_span<report.initial_span);
 assert(order=[|0;2;1;3|] || order=[|1;3;0;2|]);
 let again,again_report=Transition_order.order ~keys ~supports () in
 assert(order=again && report=again_report);
 let bits=Transition_order.bit_interleave [|3;1;2|] [|2;0;1|] in
 assert(bits=[2,0;0,0;1,0;2,1;0,1;0,2]);
 let config={Config.defaults with order="pnml"} in
 (try Config.validate config;failwith "PNML order should be rejected"
  with Status.Error(Status.Unsupported,_) -> ());
 assert(Config.defaults.order="transition-interleaved");
 print_endline "Transition-derived ROBDD ordering is deterministic and interleaves bits"

let () =
 let keys=[|"a";"b";"c";"d"|] in
 let places=Array.map(fun id->({Petri.id;initial=Z.zero}:Petri.place))keys in
 let transitions=Array.mapi(fun i id->Petri.Arcs.transition ("increment_"^id) [] [i,Z.one])keys in
 let net=Petri.{places;transitions;metadata=[]} in
 let formula=Property.Le(Property.Tokens["a"],Property.Tokens["d"]) in
 let config={Config.defaults with auto_strat=true;workers=1;exam="CTLCardinality";bound=Z.of_int 7} in
 match Auto_strategy.selected_plan (Auto_strategy.select ~check:ignore ~generic_formula:formula net config) with
 | Some(Symbolic.Reduced(_,layout,_))->
   let report=Option.get layout.ordering in
   assert(report.comparisons=1);
   assert(report.comparison_span_after=1 && report.comparison_span_before>1);
   assert(report.final_span=0)
 | _->assert false
