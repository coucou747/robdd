open Lib_mcc

let () =
  let started=Unix.gettimeofday() in
  let check ()=if Unix.gettimeofday()-.started>30. then failwith "preparation timeout" in
  let config={Config.defaults with auto_strat=true;exam="LTLCardinality";
    workers=4;timeout=3600.;memory="16GiB"} in
  let net=Pnml.parse Sys.argv.(1) in
  let structural=Reduction.analyze ~check net config in
  let facts=Reachability_feedback.create net in
  Array.iteri(fun p value->Option.iter(fun n->
    let tokens=Property.Tokens[net.places.(p).id] in
    Reachability_feedback.forbid facts (Property.Le(Property.Constant(Z.succ n),tokens));
    if Z.sign n>0 then Reachability_feedback.forbid facts
      (Property.Le(tokens,Property.Constant(Z.pred n))))value)(Reduction.constants structural);
  let net=match Reachability_feedback.reduce ~check facts with Some(net,_,_)->net | None->net in
  let queries=Property.load_ltl Sys.argv.(2) in
  let comparisons reduction=Property.ordering_comparisons ~check net
    (List.map(fun(p:Property.t)->p.formula)queries)reduction in
  let _,plan,reason=Auto_strategy.prepare ~check ~pending_properties:1
    ~comparison_supports:comparisons net config in
  match plan with
  | Symbolic.Legacy _->exit 125
  | Symbolic.Reduced(reduction,layout,_)->
    let on_the_fly=Array.for_all2 (||) (Reduction.certified reduction)
      (Reduction.invariant_bounds reduction) in
    Yojson.Safe.to_channel stdout (`Assoc[
      "ltl_on_the_fly",`Bool on_the_fly;"reason",`String reason;
      "places",`Int(Array.length net.places);
      "layout",Layout.to_json layout;"reduction",Reduction.to_json net reduction]);
    print_newline();
    exit(if on_the_fly then 1 else 0)
