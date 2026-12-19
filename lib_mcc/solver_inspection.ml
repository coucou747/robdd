open Status
open Solver_common

let prepare_checked_colored_ctl ~check ~report path properties (config:Config.t) =
 if not config.auto_strat || config.exam<>"CTLFireability" ||
    not(Colored_solve.eligible config) then None else
 match paired_colored_model path,properties with
 | Some colored,Some properties->
   let certificate=match Colored_slots.compile ~check colored with
     | Some plan when Z.gt (Colored_slots.dense_slots plan) Config.symbolic_variable_limit->
       report "checking" [];
       let net=Pnml.parse path in
       (match Colored_slots.verify_unfolding ~check plan net with
        | Error message->report "rejected" ["message",`String message];None
        | Ok unfolding->
          let formulas=Property.load properties in
          match Colored_solve.unfolded_ctl_queries ~check plan unfolding formulas with
          | None->report "unsupported_observations" [];None
          | Some queries->
            let whole,named=List.partition(fun (_,labels)->labels=[])queries in
            let name (p:Property.t)=`String p.id in
            report "certified" [
              "places",`Int(Array.length net.places);
              "transitions",`Int(Array.length net.transitions);
              "template_queries",`List(List.map(fun (p,_)->name p)whole);
              "binding_queries",`List(List.map(fun (p,_)->name p)named)];
            Some(plan,queries))
     | _->None in
   certificate
 | _->None

let inspect_auto_strat ?native_unfolder ?properties ?(bound_history=[]) path config =
 Config.validate config;
 let started=Unix.gettimeofday() in
 let check()=if Unix.gettimeofday()-.started>config.Config.timeout then fail Timeout "strategy inspection timeout" in
 let auto={config with auto_strat=true} in
 let verification=ref [] in
 let paired=if bound_history<>[] then None else
   prepare_checked_colored_ctl ~check ~report:(fun status details->
     verification:=("status",`String status)::details;
     Progress.write "paired-colored-ctl-certificate.json" (`Assoc !verification))
     path properties auto in
 match paired with
 | Some(plan,_)->`Assoc["status",`String "PREPARED";
     "auto_strategy_history",`List[Colored_solve.choice ~witnesses:false auto plan];
     "proof",Colored_solve.certificate plan;"verified_unfolding",`Assoc !verification]
 | None->
 let look_for_initial=bound_history=[] && initial_onesafe_eligible auto in
 let inspect_initial witness =
   check();
   `Assoc["status",`String "PREPARED";"auto_strategy_history",`List[initial_unsafe_choice auto];
          "proof",initial_unsafe_proof witness] in
 let inspect ?(original=true) ?properties ?generic_formula path =
   let net=Pnml.parse path in
   match if original && look_for_initial then pt_initial_unsafe_place ~check net else None with
   | Some witness->inspect_initial witness
   | None->
   let select floors =
     check();
     Auto_strategy.select ~check ?floor_bounds:floors ?properties ?generic_formula
       ?colored_model_path:(paired_colored_model path) net auto in
   let describe selected=Auto_strategy.describe_selection ~net ?properties selected in
   let first=reserve_restart_selection ~check (select None) in
   let previous=ref first in
   let floors=initial_floors net config in
   let open Yojson.Safe.Util in
   let retries=List.map(fun retry->
     List.iter(fun update->
       let place=Petri.place_index net (member "place" update |> to_string) in
       let raised=member "raised_to" update |> to_string |> Z.of_string in
       if Z.lt raised floors.(place) then fail Invalid_input "invalid bound replay: decreasing floor";
       floors.(place)<-raised
     )(member "expanded" retry |> to_list);
     let selected=reserve_restart_selection ~check
       ?previous:(selection_restart_schema !previous) (select(Some floors)) in
     let selected=if member "resume_order_preserved" retry=`Bool true then
       match selection_restart_schema !previous with
       | Some schema->fst(align_restart_selection ~check schema selected)
       | None->selected
     else selected in
     previous:=selected;
     describe selected
   )bound_history in
   `Assoc["status",`String "PREPARED";"auto_strategy_history",`List(describe first::retries)] in
 try inspect ?properties path with
 | Error(Unsupported,message) when String.starts_with ~prefix:"colored or unknown net type" message ->
   match if look_for_initial then Colored_input.initial_unsafe_place ~check path else None with
   | Some witness->inspect_initial witness
   | None->
   let slots=if bound_history=[] && auto.exam<>"StateSpace" && Colored_solve.eligible auto then Colored_slots.compile ~check path else None in
   (match slots with
    | Some plan->
      let witnesses=auto.exam="ReachabilityCardinality" &&
        Option.fold ~none:false ~some:(fun path->
            Option.is_some(Colored_solve.cardinality_witnesses auto (Property.load path)))properties in
      `Assoc["status",`String "PREPARED";"auto_strategy_history",`List[Colored_solve.choice ~witnesses auto plan];
                       "proof",Colored_solve.certificate plan]
    | None->
      let direct=if bound_history=[] && auto.exam<>"StateSpace" then Colored_input.direct ~check path auto else None in
      match direct with
      | Some plan->`Assoc["status",`String "PREPARED";"auto_strategy_history",`List[Colored_input.choice auto plan];
                         "proof",Colored_input.proof plan]
      | None->Import.with_pt ?native_unfolder path properties config (fun path properties generic_formula->inspect ~original:false ?properties ?generic_formula path))

