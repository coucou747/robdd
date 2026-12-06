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
