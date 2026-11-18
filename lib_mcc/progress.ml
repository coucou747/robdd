(* One atomic checkpoint per phase, never per state or BFS iteration. A killed
   worker may leave diagnostics, but only its final result can establish SOLVED. *)
let create ~started () =
 let destination=Option.map(fun directory->Filename.concat directory "progress.json")(Sys.getenv_opt "MCC_RUN_DIR") in
 fun phase step->match destination with
 | None->()
 | Some path->
   let temporary=path^".tmp" in
   let value=`Assoc["phase",`String phase;"step",(match step with None->`Null|Some name->`String name);
     "elapsed_seconds",`Float(max 0.(Unix.gettimeofday()-.started))] in
   Yojson.Safe.to_file temporary value;Unix.rename temporary path
