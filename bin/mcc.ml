open Lib_mcc
let emit value=Yojson.Safe.pretty_to_channel stdout value;print_newline()
let child () =
 let path=ref None and properties=ref None and yaml=ref None and history=ref None and options=ref [] in
 let inspect_auto=Array.exists((=)"--inspect-auto-strat")Sys.argv in
 let args=Array.to_list Sys.argv |> List.tl |> List.filter(fun x->
   not(List.mem x ["--child";"--inspect-config";"--analyze";"--inspect-auto-strat"])) in
 let rec parse=function
 | []->()
 | "--properties"::p::rest->properties:=Some p;parse rest
 | "--config"::p::rest->yaml:=Some p;parse rest
 | "--bound-history"::p::rest when inspect_auto->history:=Some p;parse rest
 | "--auto-strat"::(("true" | "false") as value)::rest->
   options:= !options @ ["auto-strat",value];parse rest
 | "--auto-strat"::rest->options:= !options @ ["auto-strat","true"];parse rest
 | flag::value::rest when String.starts_with ~prefix:"--" flag->
   options:= !options @ [String.sub flag 2 (String.length flag-2),value];parse rest
 | arg::rest when not(String.starts_with ~prefix:"--" arg) && !path=None ->path:=Some arg;parse rest
 | _->Status.fail Invalid_input "expected model.pnml and --option value" in
 parse args;
 let path=match !path with Some p->p | None->Status.fail Invalid_input "missing model.pnml" in
 let exam=List.assoc_opt "exam" !options |> Option.value ~default:Config.defaults.exam in
 let config=match !yaml with None->Config.defaults | Some p->Config.load ~model:path ?properties:!properties p exam {Config.defaults with exam} in
 let config=List.fold_left(fun c (k,v)->Config.apply c k v) config !options in
 Config.validate config;
 if inspect_auto then begin
   let bound_history=Option.map(fun path->Yojson.Safe.from_file path |> Yojson.Safe.Util.to_list)!history in
   emit(Solver.inspect_auto_strat ~native_unfolder:Sys.executable_name
     ?properties:!properties ?bound_history path config);exit 0
 end;
 if List.mem "--inspect-config" (Array.to_list Sys.argv) then (emit(`Assoc["status",`String "CONFIG";"model",`String path;"config",Config.to_json config]);exit 0);
 if List.mem "--analyze" (Array.to_list Sys.argv) then begin
   let started=Unix.gettimeofday() in
   let check()=if Unix.gettimeofday()-.started>config.timeout then Status.fail Timeout "preparation timeout" in
   let net=Pnml.parse path in check();
   let selection=if config.auto_strat then
     ["auto_strategy",Auto_strategy.(describe_selection ~net ?properties:!properties (select ~check ?properties:!properties net config))]
     else [] in
   emit(`Assoc(selection @ ["status",`String "PREPARED";"model_sha256",`String(Hash.sha path);
     "bound",`String(if config.bounds="certified" then "auto" else Z.to_string config.bound);"layouts",Preparation.layouts ~check net config;
     "elapsed_seconds",`Float(Unix.gettimeofday()-.started)]));exit 0
 end;
 let input=["model_sha256",`String(Solver.sha path);
   "properties_sha256",(match !properties with None->`Null | Some p->`String(Solver.sha p));
   "config",Config.to_json config] in
 Progress.start_answers input;
 let result=Solver.run ~native_unfolder:Sys.executable_name ?properties:!properties path config in
 Progress.complete_answers result;
 emit(`Assoc(["status",`String "SOLVED";"result",result] @ input))

let failure status fields =
 let message=match List.assoc_opt "message" fields with
   | Some(`String message)->message
   | _->Status.to_string status in
 Progress.journal_failure (Status.to_string status) message;
 let partial=match status with
   | Status.Timeout | Status.Out_of_memory->Progress.table_failure_fields () @ Progress.answer_snapshot ()
   | Status.Variable_limit->
     let marker=["variable_limit",`Bool true] in
     (match Progress.answer_snapshot () with
      | [] -> marker
      | answers -> ("partial",`Bool true)::marker @ answers)
   | _->[] in
 emit(`Assoc(("status",`String(Status.to_string status))::fields @ partial));
 exit 2
let help="MCC: prepare --edition 2026 --report preparation.json; --analyze model.pnml; --inspect-colored model.pnml; --inspect-auto-strat model.pnml [--bound-history history.json]; fetch|index|list --edition 2026; sweep --edition 2026 --budget 2h; model.pnml --exam StateSpace [--properties formulas.xml] [--config strategy.yaml] [--requests-ast true|false] [--multispace off|auto|force] [--colored-engine auto|unfold|factored-unfold|parametric] [--bound auto|INTEGER] [--seed-repeated-bounds true|false] [--effect-fusion true|false] [--reduction structural|none] [--auto-strat] [--strategy bfs-frontier|bfs-reached|chaining|delta-worklist|block-closure|block-delta|hierarchical-closure|explicit] [--encoding binary|one-hot|nupn] [--order transition-interleaved|transition-contiguous|interaction|nupn|leaf-6|hybrid|force|bit-interleaved] [--relation local|partitioned|global|groups-same-write|groups|groups-fixed-mask] [--relation-group-divisor 2] [--transition-repr auto|relation] [--temporaries auto|shared] [--event-order pnml|reverse|top|support] [--event-groups size|support|component|nupn|overlap] [--event-groups-fixed true|false] [--batch-limit 64] [--diagnostics false] [--profile-robdd-ops false] [--workers 4] [--timeout 30] [--memory 16GiB]"
let () =
 try
  if Array.length Sys.argv=1 || List.mem "--help" (Array.to_list Sys.argv) then print_endline help
  else if List.mem "--analyze" (Array.to_list Sys.argv) then child()
  else if List.mem "--inspect-auto-strat" (Array.to_list Sys.argv) then child()
  else if List.mem "--inspect-config" (Array.to_list Sys.argv) then child()
  else if List.mem "--child" (Array.to_list Sys.argv) then child()
  else begin
    let args=Array.to_list Sys.argv |> List.tl in
    match args with
    | ["--ltl-worker";job]->emit(Solver.run_ltl_job job)
    | "--unfold-colored"::path::memory::timeout::worker_args->
      let expires=Unix.gettimeofday()+.float_of_string timeout in
      let workers=match worker_args with n::_->int_of_string n | []->1 in
      let factor_reads=List.mem "factor-reads" worker_args in
      let empty_places=List.filter_map(fun option->
        if String.starts_with ~prefix:"empty-place=" option then
          Some(String.sub option 12 (String.length option-12))
        else None)worker_args in
      let dead_events=List.filter_map(fun option->
        if String.starts_with ~prefix:"dead-event=" option then
          Some(String.sub option 11 (String.length option-11))
        else None)worker_args in
      let check ()=if Unix.gettimeofday()>=expires then Status.fail Timeout "colored unfolding timeout" in
      (try
         let net=Colored_input.load ~check path in
         Colored_pnml.Unfold.write ~workers ~factor_reads ~empty_places ~dead_events ~check ~max_bytes:(int_of_string memory) net stdout
       with
       | Colored_pnml.Model.Unsupported message | Status.Error((Unsupported | Invalid_input),message)->
         prerr_endline message;exit 3
       | Colored_pnml.Unfold.Output_limit attempted->
         prerr_endline(Printf.sprintf "expanded PNML exceeded the configured output budget at about %d bytes" attempted);exit 4
       | Out_of_memory->
         prerr_endline "native unfolding exhausted process memory";exit 4
       | Status.Error(Timeout,message)->prerr_endline message;exit 5
       | exn->
         prerr_endline ("native colored unfolding internal error: "^Printexc.to_string exn);
         exit 2)
    | ["--inspect-colored";path]->
      (try
         let net=Colored_input.load ~check:ignore path in
         emit(`Assoc["status",`String "PREPARED";"places",`Int(Array.length net.places);
                      "transitions",`Int(Array.length net.events)])
       with Colored_pnml.Model.Unsupported message->Status.fail Unsupported message)
    | ["--yaml-json";path]->emit(Config.yaml_json path)
    | ("fetch"|"index"|"list")::_->Unix.execvp "python3" (Array.of_list("python3"::(Lib_mcc.Script_path.resolve "mcc_data.py")::args))
    | "prepare"::rest->Unix.execvp "python3" (Array.of_list("python3"::(Lib_mcc.Script_path.resolve "mcc_prepare.py")::"--executable"::Sys.executable_name::rest))
    | "sweep"::rest->Unix.execvp "python3" (Array.of_list("python3"::(Lib_mcc.Script_path.resolve "mcc_sweep.py")::"--executable"::Sys.executable_name::rest))
    | _->Unix.execvp "python3" (Array.of_list("python3"::(Lib_mcc.Script_path.resolve "mcc_run.py")::"--executable"::Sys.executable_name::"--"::args))
  end
 with
 | Solver.Adaptive_error(status,message,bound_history)->failure status ["message",`String message;"bound_history",bound_history]
 | Status.Error(status,message)->failure status ["message",`String message]
 | Out_of_memory->failure Status.Out_of_memory []
 | Sys_error message ->
   Progress.journal_failure "INVALID_INPUT" message;
   emit(`Assoc["status",`String "INVALID_INPUT";"message",`String message]);exit 2
 | exn->
   let message=Printexc.to_string exn in
   Progress.journal_failure "INTERNAL_ERROR" message;
   emit(`Assoc["status",`String "INTERNAL_ERROR";"message",`String message]);exit 2
