open Lib_mcc

module B = Robdds.C68MT.Make(struct let workers=1 let segments=64 end)(Symbolic.V)
module S = Symbolic.Make(B)

let () =
  let fixture=Sys.argv.(1) in
  let net=Pnml.parse(Filename.concat fixture "model.pnml") in
  let queries=Property.load_ltl(Filename.concat fixture "properties.xml") in
  let config={Config.defaults with auto_strat=true;exam="LTLCardinality";
    workers=1;timeout=3600.;profile_robdd_ops=true} in
  let prepare config queries =
    let comparisons reduction=Property.ordering_comparisons ~check:ignore net
      (List.map(fun (p:Property.t)->p.formula)queries)reduction in
    Auto_strategy.prepare ~check:ignore ~comparison_supports:comparisons
      ~pending_properties:(List.length queries) net config in
  let resource=Array.find_index(fun (p:Petri.place)->p.id="resource_c1")net.places |> Option.get in
  let normal,plan,_=prepare config queries in
  let reduction,layout=match plan with
    | Symbolic.Reduced(reduction,layout,_)->reduction,layout
    | _->assert false in
  assert(Z.equal layout.required (Z.of_int 249));
  assert(Z.equal layout.state (Z.of_int 230));
  assert(Config.backend layout.required=Config.C68mt);
  assert(List.mem_assoc resource (Reduction.equations reduction));
  assert(not(List.mem resource (Reduction.retained_guards reduction)));
  assert((Option.get layout.ordering).incidences=223);
  assert(Option.is_none layout.positions);
  assert(normal.profile_robdd_ops && not normal.diagnostics);
  (* The ordinary profiled solve must still use the small certified universe. *)
  Robdds.C68MT.with_deadline ~seconds:5. (fun()->
    let model=S.Compile.compile_prepared ~automatic:true ~defer_event_relations:true
      ~backend:Config.C68mt plan net normal in
    let domain=S.Model.domain model in
    assert(B.count_nodes domain<10_000));
  let contexts,selection=Auto_strategy.ltl_context_groups ~check:ignore ~certified_bounds:[] net config queries in
  assert(List.map List.length contexts=[1;1]);
  assert(Yojson.Safe.Util.member "reason" selection=`String "comparison_specific_orders");
  let first=List.hd queries in
  let compatible,_=Auto_strategy.ltl_context_groups ~check:ignore ~certified_bounds:[] net config
    [first;{first with id="same_formula"}] in
  assert(List.map List.length compatible=[2]);
  List.iter(fun queries->
    let _,plan,_=prepare config queries in
    match plan with
    | Symbolic.Reduced(_,layout,_)->
      let report=Option.get layout.ordering in
      let p=List.hd queries in
      if String.ends_with ~suffix:"-08" p.Property.id then assert(report.comparison_span_after=2)
      else assert(report.final_span=622)
    | _->assert false)contexts;
  (* The strict domain materializes the guard and must use contiguous fields.
     Its independent-bound estimate is checked against the actual native BDD. *)
  let strict,plan,_=prepare {config with diagnostics=true} queries in
  let reduction,layout=match plan with
    | Symbolic.Reduced(reduction,layout,_)->reduction,layout
    | _->assert false in
  assert(Z.equal layout.required (Z.of_int 257));
  assert(List.mem resource (Reduction.retained_guards reduction));
  let contiguous=Layout.contiguous_positions layout in
  assert(layout.positions=Some contiguous);
  let interleaved_cost=Layout.bound_domain_nodes reduction layout (Layout.bit_order layout) in
  let contiguous_cost=Layout.bound_domain_nodes reduction layout contiguous in
  assert(Z.gt interleaved_cost (Z.of_string "1000000000000"));
  assert(Z.equal contiguous_cost (Z.of_int 221));
  Robdds.C68MT.with_deadline ~seconds:5. (fun()->
    let model=S.Compile.compile_prepared ~automatic:false ~defer_event_relations:true
      ~backend:Config.C68mt plan net strict in
    let domain=S.Model.domain model in
    let actual=B.count_nodes domain in
    (* C68MT folds the six lowest variables into a truth-table leaf. *)
    if actual>Z.to_int contiguous_cost || actual<Z.to_int contiguous_cost-6 then
      failwith(Printf.sprintf "strict domain has %d nodes, predicted %s" actual (Z.to_string contiguous_cost)));
  print_endline "CryptoMiner: conserved resource equation, comparison-specific orders and small strict domain"
