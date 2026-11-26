let solve ~check ~progress ~variables ~bound net properties =
 progress "ltl_explicit_graph";
 let graph=Explicit.explore ~check ~bound net in
 progress "ltl_graph_export";
 let input=Filename.temp_file "mcc-ltl" ".json" and output=Filename.temp_file "mcc-ltl-result" ".json" in
 Fun.protect ~finally:(fun()->Sys.remove input;Sys.remove output) (fun()->
  let data=`Assoc["variables",`Int variables;"places",`List(Array.to_list(Array.map(fun (p:Petri.place)->`String p.id) net.Petri.places));
   "transitions",`List(Array.to_list(Array.map(fun (tr:Petri.transition)->`String tr.id)net.transitions));
   "states",`List(Array.to_list(Array.map(fun m->`List(Array.to_list(Array.map(fun n->`String(Z.to_string n))m)))graph.states));
   "edges",`List(Array.to_list(Array.map(fun es->`List(List.map(fun (tr,i)->`List[`String tr;`Int i])es))graph.edges))] in
  Yojson.Safe.to_file input data;
  progress "ltl_product";
  let fd=Unix.openfile output [Unix.O_WRONLY;Unix.O_TRUNC] 0o600 in
  let pid=Unix.create_process "python3" [|"python3";"scripts/mcc_ltl.py";input;properties|] Unix.stdin fd Unix.stderr in
  Unix.close fd;let _,status=Unix.waitpid [] pid in check();
  let result=Yojson.Safe.from_file output in
  match status,Yojson.Safe.Util.member "status" result with
  | Unix.WEXITED 0,`String "SOLVED" ->(match Yojson.Safe.Util.member "verdicts" result with `Assoc a->a,result | _->Status.fail Internal_error "invalid LTL verdicts")
  | _,`String "UNSUPPORTED" ->Status.fail Unsupported (Yojson.Safe.Util.member "message" result |> Yojson.Safe.Util.to_string)
  | _->Status.fail Invalid_input (Yojson.Safe.to_string result))
