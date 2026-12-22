open Lib_mcc

let write path text=Out_channel.with_open_text path(fun out->output_string out text)
let with_env name value run =
  let previous=Sys.getenv_opt name in
  Fun.protect ~finally:(fun()->Unix.putenv name (Option.value ~default:"" previous))
    (fun()->Unix.putenv name value;run())
let rec remove path=match (Unix.lstat path).Unix.st_kind with
  | Unix.S_DIR->Array.iter(fun name->remove(Filename.concat path name))(Sys.readdir path);Unix.rmdir path
  | _->Sys.remove path
let temporary run =
  let directory=Filename.temp_file "mcc-cooperative-" "" in
  Sys.remove directory;Unix.mkdir directory 0o700;
  Fun.protect ~finally:(fun()->remove directory)(fun()->run directory)
let model tokens=Printf.sprintf
  "<pnml><net id='n' type='http://www.pnml.org/version-2009/grammar/ptnet'><page id='p'>\
   <place id='stock'><initialMarking><text>%d</text></initialMarking></place>\
   <transition id='drain'/><arc id='a' source='stock' target='drain'/>\
   </page></net></pnml>" tokens
let properties="<property-set>\
 <property><id>easy</id><formula><all-paths><globally><integer-le><integer-constant>0</integer-constant><tokens-count><place>stock</place></tokens-count></integer-le></globally></all-paths></formula></property>\
 <property><id>drained</id><formula><all-paths><finally><integer-le><tokens-count><place>stock</place></tokens-count><integer-constant>0</integer-constant></integer-le></finally></all-paths></formula></property>\
 </property-set>"

let () = temporary(fun directory->
  let net=Filename.concat directory "model.pnml" and queries=Filename.concat directory "queries.xml" in
  write net (model 1);write queries properties;
  let marker=Filename.concat directory "compiler-started" in
  write (Filename.concat directory "mcc_ltl.py")
    (Printf.sprintf "import os, signal, time\nopen(%S, 'w').write(str(os.getpid()))\nsignal.signal(signal.SIGTERM, signal.SIG_IGN)\ntime.sleep(60)\n" marker);
  let began=Unix.gettimeofday() in
  with_env "MCC_SCRIPT_DIR" directory(fun()->
    match Solver.run_pt ~properties:queries net
      {Config.defaults with exam="LTLCardinality";auto_strat=false;requests_ast=false;reduction="none";
       bounds="uniform";workers=1;timeout=1.;memory="512MiB"} with
    | _->assert false
    | exception Status.Error(Status.Timeout,_)->());
  assert(Sys.file_exists marker);
  assert(Unix.gettimeofday()-.began<3.))

let () = temporary(fun directory->
  let net=Filename.concat directory "model.pnml" and queries=Filename.concat directory "queries.xml" in
  write net (model 20000);write queries properties;
  write (Filename.concat directory "mcc_ltl.py") "import time\ntime.sleep(60)\n";
  let unexpected=Filename.concat directory "unexpected-worker" in
  let fake=Filename.concat directory "worker" in
  write fake (Printf.sprintf "#!/bin/sh\ntouch '%s'\nexit 1\n" unexpected);
  Unix.chmod fake 0o700;
  with_env "MCC_SCRIPT_DIR" directory(fun()->with_env "MCC_RUN_DIR" directory(fun()->
    Progress.start_answers [];
    Fun.protect ~finally:(fun()->Progress.answers:=None)(fun()->
      (try
         let result=Solver.run ~native_unfolder:fake ~properties:queries net
           {Config.defaults with exam="LTLCardinality";auto_strat=true;profile_robdd_ops=true;
            workers=1;timeout=4.;memory="512MiB"} in
         let open Yojson.Safe.Util in
         assert(result |> member "verdicts" |> member "easy" = `Bool true)
       with Status.Error(Status.Timeout,_) | Solver.Adaptive_error(Status.Timeout,_,_)->());
      assert(not(Sys.file_exists unexpected));
      let open Yojson.Safe.Util in
      let profile=Yojson.Safe.from_file(Filename.concat directory "ltl-schedule-profile.json") in
      let attempts=profile |> member "attempts" |> to_list in
      assert(List.length(List.filter(fun attempt->
        attempt |> member "event" = `String "context_start")attempts)=1);
      assert(not(List.exists(fun attempt->
        attempt |> member "event" = `String "cooperative_probe")attempts));
      let partial=Yojson.Safe.from_file(Filename.concat directory "partial-result.json") in
      assert(partial |> member "result" |> member "verdicts" |> member "easy" = `Bool true))));
  print_endline "Cooperative temporal budgets interrupt the compiler and retain published proofs without MCC workers")
