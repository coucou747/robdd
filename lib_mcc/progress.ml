(* Atomic checkpoints at phase changes and selected exploration rounds. A killed
   worker may leave diagnostics, but only its final result can establish SOLVED. *)
let create ?(filename="progress.json") ~started () =
 let destination=Option.map(fun directory->Filename.concat directory filename)(Sys.getenv_opt "MCC_RUN_DIR") in
 fun ?(details=[]) phase step->match destination with
 | None->()
 | Some path->
   let temporary=path^".tmp" in
   let value=`Assoc(["phase",`String phase;"step",(match step with None->`Null|Some name->`String name);
     "elapsed_seconds",`Float(max 0.(Unix.gettimeofday()-.started))] @ details) in
   Yojson.Safe.to_file temporary value;Unix.rename temporary path
