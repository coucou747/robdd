open Lib_mcc

let with_model ~source run =
 let path,ch=Filename.open_temp_file "wide-direct-proof" ".pnml" in
 Fun.protect ~finally:(fun()->close_out_noerr ch;Sys.remove path)(fun()->
   output_string ch "<pnml><net id='wide' type='http://www.pnml.org/version-2009/grammar/ptnet'><page id='p'>";
   for i=0 to 10000 do
     Printf.fprintf ch "<place id='p%d'><initialMarking><text>1</text></initialMarking></place>" i;
     Printf.fprintf ch "<transition id='t%d'/><arc id='a%d' source='p%d' target='t%d'/>" i i i i
   done;
   if source then
     output_string ch "<transition id='source'/><arc id='produce' source='source' target='p0'/>";
   output_string ch "</page></net></pnml>";
   close_out ch;
   run path)

let config={Config.defaults with workers=1;requests_ast=false;timeout=30.}

let expect_proof result kind id verdict =
 let open Yojson.Safe.Util in
 assert(Z.gt (Z.of_int(member "variables" result |> to_int)) Config.symbolic_variable_limit);
 assert(member "implementation" result=`Null);
 assert(member "proof" result |> member "kind" = `String kind);
 assert(member "verdicts" result |> member id = verdict)

let expect_variable_limit run =
 match run () with
 | exception Status.Error(Status.Variable_limit,_) -> ()
 | _ -> assert false

let () =
 with_model ~source:false (fun path->
   let onesafe={config with exam="OneSafe"} in
   expect_proof (Solver.run_pt path onesafe) "certified_place_bounds" "OneSafe" (`Bool true);
   expect_variable_limit (fun ()->Solver.run_pt path {onesafe with diagnostics=true});
   let properties,out=Filename.open_temp_file "wide-bound" ".xml" in
   Fun.protect ~finally:(fun()->close_out_noerr out;Sys.remove properties)(fun()->
     output_string out "<property-set><property><id>bound</id><formula><place-bound><place>p0</place></place-bound></formula></property></property-set>";
     close_out out;
     let result=Solver.run_pt ~properties path {config with exam="UpperBounds"} in
     expect_proof result "certified_bounds_with_firing_witnesses" "bound" (`String "1")));
 with_model ~source:true (fun path->
   let result=Solver.run_pt path {config with exam="ReachabilityDeadlock"} in
   expect_proof result "certified_deadlock_cover" "deadlock" (`Bool false));
 print_endline "Direct proofs run before the global ROBDD variable limit"
