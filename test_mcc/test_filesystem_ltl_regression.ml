(* Standalone regression reproducer; see fixtures/filesystem_ltl12/README.md. *)
open Lib_mcc

let () = if Sys.getenv_opt "ROBDD_C68MT_MEMORY_LIMIT"=None then
  Unix.putenv "ROBDD_C68MT_MEMORY_LIMIT" "3221225472"
module B = Robdds.C68MT.Make(struct let workers=4 let segments=64 end)(Symbolic.V)
module S = Symbolic.Make(B)
module L = Ltl.Make(B)
let preparation_finished=ref false

let run () =
  let fixture=Sys.argv.(1) in
  let strategy=if Array.length Sys.argv>2 then Sys.argv.(2) else "auto" in
  if not(List.mem strategy ["auto";"forward";"on-the-fly"]) then invalid_arg "fixture strategy";
  let prepare_seconds=if Array.length Sys.argv>3 then float_of_string Sys.argv.(3) else 60. in
  if not(Float.is_finite prepare_seconds) || prepare_seconds<=0. then invalid_arg "preparation budget";
  let path name=Filename.concat fixture name in
  let began=Unix.gettimeofday() in
  let check_prepare ()=
    if Unix.gettimeofday()-.began>prepare_seconds then Status.fail Status.Timeout "fixture preparation" in
  let config={Config.defaults with auto_strat=true;exam="LTLCardinality";
    timeout=3600.;workers=4;memory="16GiB"} in
  let net=Pnml.parse(path "model.pnml") in
  (* Reproduce the structural constant-place removal preceding the shared
     temporal context, without rerunning the other fifteen LTL properties. *)
  let structural=Reduction.analyze ~check:check_prepare net config in
  let facts=Reachability_feedback.create net in
  Array.iteri(fun p value->Option.iter(fun n->
    let tokens=Property.Tokens[net.places.(p).id] in
    Reachability_feedback.forbid facts (Property.Le(Property.Constant(Z.succ n),tokens));
    if Z.sign n>0 then Reachability_feedback.forbid facts
      (Property.Le(tokens,Property.Constant(Z.pred n))))value)(Reduction.constants structural);
  let net=match Reachability_feedback.reduce ~check:check_prepare facts with
    | Some(net,_,_)->net | None->net in
  assert(Array.length net.places=551);
  let queries=Property.load_ltl(path "properties.xml") in
  let comparisons reduction=Property.ordering_comparisons ~check:check_prepare net
    (List.map(fun(p:Property.t)->p.formula)queries)reduction in
  let config,plan,_=Auto_strategy.prepare ~check:check_prepare ~pending_properties:1
    ~comparison_supports:comparisons net config in
  let admissible=match plan with
    | Symbolic.Reduced(reduction,_,_)->Array.for_all2 (||)
        (Reduction.certified reduction)(Reduction.invariant_bounds reduction)
    | Symbolic.Legacy _->false in
  if strategy="on-the-fly" && not admissible then
    invalid_arg "on-the-fly requires certified bounds";
  let on_the_fly=strategy<>"forward" && admissible in
  Printf.printf "FileSystem LTL12: strategy %s\n%!" (if on_the_fly then "on-the-fly" else "forward-reachable");
  let model,domain=Robdds.C68MT.with_deadline
      ~seconds:(max 0. (prepare_seconds-.(Unix.gettimeofday()-.began))) (fun()->
    let model=S.Compile.compile_prepared ~check:check_prepare ~automatic:true
      ~defer_event_relations:true ~backend:Config.C68mt plan net config in
    Printf.printf "FileSystem LTL12: symbolic compilation %.3fs\n%!" (Unix.gettimeofday()-.began);
    let domain=if on_the_fly then S.Model.domain model else
      B.with_operation_check ~check:check_prepare (fun()->
        S.Explore.explore ~check:check_prepare
          ~on_round:(fun round->if round mod 100=0 then
            Printf.printf "FileSystem LTL12: reachability round %d, %.3fs\n%!"
              round (Unix.gettimeofday()-.began))
          ~and_exists_bounded:B.and_exists_bounded model) in
    model,domain) in
  Printf.printf "FileSystem LTL12: preparation %.3fs, domain %d nodes\n%!"
    (Unix.gettimeofday()-.began)(B.count_nodes domain);
  preparation_finished:=true;
  let started=Unix.gettimeofday() in
  let deadline=started+.10. in
  let check ()=if Unix.gettimeofday()>=deadline then
    Status.fail Status.Timeout "FileSystem LTL12 fixed point exceeded 10 seconds" in
  let last=ref `Null in
  let profile fields=last:=`Assoc fields in
  let previous=Sys.getenv_opt "MCC_SCRIPT_DIR" in
  let solve ()=
    Unix.putenv "MCC_SCRIPT_DIR" fixture;
    Robdds.C68MT.with_deadline ~seconds:10. (fun()->
      L.solve ~check ~progress:ignore ~deadline
        ~reclaim:(fun()->Gc.full_major();Robdds.C68MT.collect())
        ~profile ~automatic:true ~on_the_fly
        ~with_operation_check:B.with_operation_check
        ~and_exists_bounded:B.and_exists_bounded model domain (path "properties.xml")) in
  try
    let verdicts,_=Fun.protect
      ~finally:(fun()->Unix.putenv "MCC_SCRIPT_DIR" (Option.value ~default:"" previous)) solve in
    assert(List.assoc "FileSystem-PT-N05I10B10-LTLCardinality-12" verdicts=`Bool true);
    Printf.printf "FileSystem LTL12: true, fixed point %.3fs\n%!" (Unix.gettimeofday()-.started)
  with exn->
    Printf.eprintf "FileSystem LTL12: %s\n%s\n%!"
      (Printexc.to_string exn)(Yojson.Safe.to_string !last);
    raise exn

let () =
  try run () with
  | (Robdds.C68MT.Deadline_exceeded | Out_of_memory |
     Status.Error((Status.Timeout | Status.Out_of_memory),_)) as exn
      when not !preparation_finished ->
    Printf.eprintf "FileSystem LTL12: preparation incomplete; skip bisect classification: %s\n%!"
      (Printexc.to_string exn);
    exit 125
