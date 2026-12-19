open Status

let replace_pt_variant path =
 let needle="-PT-" and replacement="-COL-" in
 let n=String.length path and m=String.length needle in
 let rec replace i acc found =
   if i>=n then if found then Some(String.concat "" (List.rev acc)) else None
   else if i+m<=n && String.sub path i m=needle then
     replace (i+m) (replacement::acc) true
   else replace (i+1) (String.make 1 path.[i]::acc) found in
 replace 0 [] false

let equivalence_marker path marker =
 try
   let channel=open_in_bin (Filename.concat (Filename.dirname path) marker) in
   Fun.protect ~finally:(fun()->close_in_noerr channel)
     (fun()->String.trim (input_line channel)="TRUE")
 with Sys_error _ | End_of_file -> false

let paired_colored_model path =
 match replace_pt_variant path with
 | Some colored when Sys.file_exists colored && equivalence_marker path "equiv_col" -> Some colored
 | _->None

let catalogue_equivalence path colored =
 if not(equivalence_marker colored "equiv_pt") then None else
 try
   let root=Unix.realpath "data_mcc" in
   let entries=Catalogue.load ~path:(Filename.concat root "catalogue.json") () in
   let lookup path kind =
     let absolute=Unix.realpath path in
     List.find_opt(fun (entry:Catalogue.instance)->
       entry.kind=kind && Filename.concat root entry.model_path=absolute)entries in
   match lookup path Catalogue.PT,lookup colored Catalogue.Colored with
   | Some pt,Some col when pt.edition=col.edition && pt.provenance=col.provenance
       && pt.sha256=Hash.sha path && col.sha256=Hash.sha colored ->
     Some(`Assoc["kind",`String "official_colored_equivalent";
       "pt_sha256",`String pt.sha256;"colored_sha256",`String col.sha256])
   | _->None
 with Unix.Unix_error _ | Sys_error _ | Error(Invalid_input,_) -> None
let sha=Hash.sha
exception Adaptive_error of Status.t * string * Yojson.Safe.t
let initial_floors net (config:Config.t) =
 Array.map(fun (place:Petri.place)->Z.max config.bound place.initial)net.Petri.places

let restartable_profile (profile:Config.t) plan =
 profile.exam="StateSpace" && profile.strategy="block-delta" &&
 Config.local_relation profile &&
 Z.leq (Symbolic.required_variables plan) Config.symbolic_variable_limit &&
 Config.backend (Symbolic.required_variables plan)=Config.Table

let selection_restart_schema = function
 | Auto_strategy.Symbolic_plan(profile,plan,_)
 | Auto_strategy.Symmetric_plan(profile,plan,_,_,_,None) when restartable_profile profile plan->
   Symbolic.restart_schema profile plan
 | _->None

let reserve_restart_selection ~check ?previous selected =
 let reserve profile plan rebuild =
   if not(restartable_profile profile plan) then selected else
   match Symbolic.reserve_restart_plan ~check ?previous profile plan with
   | None->selected
   | Some plan->rebuild plan in
 match selected with
 | Auto_strategy.Symbolic_plan(profile,plan,reason)->
   reserve profile plan (fun plan->Auto_strategy.Symbolic_plan(profile,plan,reason))
 | Auto_strategy.Symmetric_plan(profile,plan,reason,net,symmetry,None)->
   reserve profile plan (fun plan->Auto_strategy.Symmetric_plan(profile,plan,reason,net,symmetry,None))
 | _->selected

let align_restart_selection ~check schema selected =
 let align profile plan rebuild =
   if not(restartable_profile profile plan) then selected,false else
   match Symbolic.restart_schema profile plan with
   | Some next when Option.is_some(Symbolic.restart_mapping schema next)->selected,false
   | _->match Symbolic.align_restart_plan ~check schema profile plan with
     | None->selected,false
     | Some plan->rebuild plan,true in
 match selected with
 | Auto_strategy.Symbolic_plan(profile,plan,reason)->
   align profile plan (fun plan->Auto_strategy.Symbolic_plan(profile,plan,reason))
 | Auto_strategy.Symmetric_plan(profile,plan,reason,net,symmetry,None)->
   align profile plan (fun plan->Auto_strategy.Symmetric_plan(profile,plan,reason,net,symmetry,None))
 | _->selected,false

let deadlock_trace transitions markings =
 `Assoc["transitions",`List(List.map(fun id->`String id)transitions);
   "markings",`List(List.map(fun marking->
     `List(Array.to_list(Array.map(fun n->`String(Z.to_string n))marking)))markings)]

let initial_onesafe_eligible (config:Config.t) =
 config.exam="OneSafe" && config.bounds="certified" && not config.diagnostics
 && (config.auto_strat || config.strategy<>"explicit")

let pt_initial_unsafe_place ~check net =
 Array.find_map(fun (place:Petri.place)->
   check();
   if Z.gt place.initial Z.one then Some(place.id,place.initial) else None)net.Petri.places

let transfer_stable_marking ~check (net:Petri.t) =
 let exception Other_effect in
 let count=Array.length net.places in
 let outgoing=Array.make count [] in
 try
   Array.iter(fun (tr:Petri.transition)->
     check();
     if tr.delta<>[] then
       match tr.pre,tr.post with
       | [src,a],[dst,b] when src<>dst && Z.equal a Z.one && Z.equal b Z.one->
         outgoing.(src)<-(dst,tr.id)::outgoing.(src)
       | _->raise Other_effect)net.transitions;
   let positive=Array.map(fun (p:Petri.place)->Z.sign p.initial>0)net.places in
   let reachable=Array.copy positive and pending=Queue.create () in
   let arrived=Array.make count None and departed=Array.make count None in
   Array.iteri(fun p marked->
     if marked then begin
       Queue.add p pending;
       match outgoing.(p) with (_,id)::_->departed.(p)<-Some id | []->()
     end)positive;
   while not(Queue.is_empty pending)do
     check();
     let src=Queue.take pending in
     List.iter(fun (dst,id)->
       if arrived.(dst)=None && (not positive.(dst) || outgoing.(dst)=[]) then
         arrived.(dst)<-Some(src,id);
       if not reachable.(dst) then begin
         reachable.(dst)<-true;
         Queue.add dst pending
       end)outgoing.(src)
   done;
   (* Each path of unit transfers can move one token without changing the
      intermediate counts. A marked sink can only gain from another source. *)
   let stable=Array.find_mapi(fun p (place:Petri.place)->
     if arrived.(p)=None && departed.(p)=None then Some place.id else None)net.places in
   let proof=match stable with
     | Some id->["stable_place",`String id]
     | None->
       let witnesses=Array.to_list(Array.mapi(fun p (place:Petri.place)->
         match departed.(p),arrived.(p) with
         | Some id,_->`Assoc["place",`String place.id;"departure",`String id]
         | None,Some(src,id)->`Assoc["place",`String place.id;
             "from",`String net.places.(src).id;"arrival",`String id]
         | None,None->assert false)net.places) in
       ["witnesses",`List witnesses] in
   Some(Option.is_some stable,`Assoc(("kind",`String "stable_marking_unit_transfers")::proof))
 with Other_effect->None

let stable_marking_proof_result ~start ~parsed
    ~(progress : ?details:(string * Yojson.Safe.t) list -> string -> string option -> unit)
    (implementation,answer,proof) =
 progress ~details:["proof",proof] "properties" (Some implementation);
 let verdict="StableMarking",`Bool answer in
 Progress.verdict verdict;
 let finished=Unix.gettimeofday() in
 `Assoc["implementation",`String implementation;"states",`Null;
   "deadlocks",`Null;"nodes",`Null;"variables",`Int 0;
   "verdicts",`Assoc[verdict];
   "reachability_complete",`Bool false;"proof",proof;
   "trace",`Null;
   "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float 0.;
     "solve",`Float 0.;"properties",`Float(finished-.parsed);"count_exact",`Float 0.]]

let initial_unsafe_kind="initial_unsafe_marking"
let initial_unsafe_proof (place,tokens) =
 `Assoc["kind",`String initial_unsafe_kind;"place",`String place;"tokens",`String(Z.to_string tokens)]

let initial_unsafe_choice config =
 `Assoc["reason",`String initial_unsafe_kind;"implementation",`String "initial_marking";
        "variables",`Null;"options",Config.to_json config]

let initial_unsafe_result ~start ~parsed ~check
    ~(progress : ?details:(string * Yojson.Safe.t) list -> string -> string option -> unit)
    (config:Config.t) witness =
 check();
 let proof=initial_unsafe_proof witness in
 let automatic=if config.auto_strat then begin
   let choice=initial_unsafe_choice config in
   let history=`List[choice] in
   Progress.write "auto-strategy-history.json" history;
   ["auto_strategy",choice;"auto_strategy_history",history]
 end else [] in
 progress ~details:(("proof",proof)::automatic) "properties" (Some initial_unsafe_kind);
 let finished=Unix.gettimeofday() in
 `Assoc(automatic @ [
   "implementation",`String "initial_marking";"states",`Null;"deadlocks",`Null;
   "nodes",`Null;"variables",`Null;"trace",`Null;"bound_history",`List[];
   "verdicts",`Assoc["OneSafe",`Bool false];"reachability_complete",`Bool false;"proof",proof;
   "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float 0.;"solve",`Float 0.;
     "properties",`Float(finished-.parsed);"count_exact",`Float 0.]])

let xml_escape text =
 let buffer=Buffer.create(String.length text) in
 String.iter(function
   | '&'->Buffer.add_string buffer "&amp;" | '<'->Buffer.add_string buffer "&lt;"
   | '>'->Buffer.add_string buffer "&gt;" | '"'->Buffer.add_string buffer "&quot;"
   | '\''->Buffer.add_string buffer "&apos;" | c->Buffer.add_char buffer c) text;
 Buffer.contents buffer

let write_component_pnml filename (net:Petri.t) =
 let ch=open_out_bin filename in
 Fun.protect ~finally:(fun()->close_out_noerr ch) (fun()->
   output_string ch "<pnml xmlns=\"http://www.pnml.org/version-2009/grammar/pnml\"><net id=\"request-component\" type=\"http://www.pnml.org/version-2009/grammar/ptnet\"><page id=\"page\">";
   Array.iter(fun (place:Petri.place)->
     Printf.fprintf ch "<place id=\"%s\">" (xml_escape place.id);
     if not(Z.equal place.initial Z.zero) then
       Printf.fprintf ch "<initialMarking><text>%s</text></initialMarking>" (Z.to_string place.initial);
     output_string ch "</place>")net.places;
   Array.iter(fun (transition:Petri.transition)->Printf.fprintf ch "<transition id=\"%s\"/>" (xml_escape transition.id))net.transitions;
   let arc=ref 0 in
   let write_arc source target weight=
     let id= !arc in incr arc;
     Printf.fprintf ch "<arc id=\"a%d\" source=\"%s\" target=\"%s\"" id (xml_escape source) (xml_escape target);
     if not(Z.equal weight Z.one) then Printf.fprintf ch "><inscription><text>%s</text></inscription></arc>" (Z.to_string weight)
     else output_string ch "/>" in
   Array.iter(fun (transition:Petri.transition)->
     List.iter(fun (place,weight)->write_arc net.places.(place).id transition.id weight)transition.pre;
     List.iter(fun (place,weight)->write_arc transition.id net.places.(place).id weight)transition.post)net.transitions;
   output_string ch "</page></net></pnml>")

let solve_independent_state_space ~check ~run_component (config:Config.t)
    (product:Problem_graph.decomposition) =
 let open Yojson.Safe.Util in
 try
   let local=Array.map(fun (component:Problem_graph.component)->
     check();
     if Array.length component.net.transitions=0 then begin
       let sum,maximum=Array.fold_left(fun (sum,maximum) (place:Petri.place)->
         Z.add sum place.initial,Z.max maximum place.initial)(Z.zero,Z.zero)component.net.places in
       `Assoc["states",`String "1";"transitions",`String "0";
         "max_token_per_marking",`String(Z.to_string sum);
         "max_token_in_place",`String(Z.to_string maximum);
         "variables",`Int 0;"state_variables",`Int 0;"timings",`Assoc[]]
     end else begin
       Gc.full_major();
       let filename=Filename.temp_file "mcc-request-component" ".pnml" in
       Fun.protect ~finally:(fun()->try Sys.remove filename with _->()) (fun()->
         write_component_pnml filename component.net;
         let result=run_component filename None {config with requests_ast=false;exam="StateSpace"} in
         Gc.full_major();Robdds.C68MT.collect();result)
     end) product.children in
   let field name result=result |> member name |> to_string |> Z.of_string in
   let states=Array.map(field "states")local in
   let transitions=Array.map(field "transitions")local in
   let max_tokens=Array.map(field "max_token_per_marking")local in
   let max_place=Array.fold_left(fun maximum result->Z.max maximum(field "max_token_in_place" result))Z.zero local in
   let component_count=Array.length states in
   let prefixes=Array.make (component_count+1) Z.one in
   Array.iteri(fun i count->prefixes.(i+1)<-Z.mul prefixes.(i) count)states;
   let total_states=prefixes.(component_count) in
   (* Each arc-free transition is enabled at every global marking. *)
   let global_transitions=Array.fold_left(fun count component->
     if component=Problem_graph.global_component then count+1 else count) 0 product.certificate.transition_component in
   let global_firings=Z.mul (Z.of_int global_transitions) total_states in
   let suffix=ref Z.one and total_transitions=ref global_firings in
   for i=component_count-1 downto 0 do
     (* Weight local firings by the markings before and after this component. *)
     let weighted=Z.mul (Z.mul transitions.(i) prefixes.(i)) !suffix in
     total_transitions:=Z.add !total_transitions weighted;
     suffix:=Z.mul states.(i) !suffix
   done;
   let total_max_tokens=Array.fold_left Z.add Z.zero max_tokens in
   Some(`Assoc[
     "implementation",`String "independent_components";
     "states",`String(Z.to_string total_states);
     "transitions",`String(Z.to_string !total_transitions);
     "max_token_per_marking",`String(Z.to_string total_max_tokens);
     "max_token_in_place",`String(Z.to_string max_place);
     "verdicts",`Assoc[];"reachability_complete",`Bool true;
     "variables",`Int(Array.fold_left(fun total result->total+(result |> member "variables" |> to_int))0 local);
     "state_variables",`Int(Array.fold_left(fun total result->total+(result |> member "state_variables" |> to_int))0 local);
     "nodes",`Null;"nodes_source",`Null;"counting",`Null;
     "components",`List(Array.to_list(Array.mapi(fun i result->`Assoc[
       "component",`Int i;"states",member "states" result;"transitions",member "transitions" result;
       "max_token_per_marking",member "max_token_per_marking" result;
       "max_token_in_place",member "max_token_in_place" result;
       "variables",member "variables" result;"timings",member "timings" result])local));
     "trace",`Null;"ltl",`Null])
 with
 | Status.Error _ -> None
 | Out_of_memory -> Gc.full_major();Robdds.C68MT.collect();None

let deadlock_result ~implementation ~details proof trace deadlock =
 Progress.verdict ("deadlock",`Bool deadlock);
 `Assoc(["implementation",`String implementation;"states",`Null;
   "deadlocks",(if deadlock then `Null else `String "0");"nodes",`Null;"variables",`Int 0;
   "verdicts",`Assoc["deadlock",`Bool deadlock];"reachability_complete",`Bool false;
   "proof",proof;"trace",trace] @ details)

let solve_independent_deadlock ~check ~run_component config (net:Petri.t)
    (product:Problem_graph.decomposition) =
 let open Yojson.Safe.Util in
 let component_count=Array.length product.children in
 let answer profiles proof trace deadlock =
   Some(deadlock_result ~implementation:"independent_components"
     ~details:["components",`Int component_count;"component_profiles",`List(List.rev profiles)]
     proof trace deadlock) in
 let replay transitions =
   let by_id=Hashtbl.create (Array.length net.transitions) in
   Array.iter(fun (tr:Petri.transition)->check();Hashtbl.add by_id tr.id tr)net.transitions;
   let initial=Petri.initial net in
   let exception Invalid_witness in
   try
     let final,markings=List.fold_left(fun (marking,markings) id->
       check();
       match Hashtbl.find_opt by_id id with
       | Some tr when Petri.enabled tr marking->
         let next=Petri.fire tr marking in next,next::markings
       | _->raise Invalid_witness) (initial,[initial]) transitions in
     if Array.exists(fun tr->check();Petri.enabled tr final)net.transitions then None
     else Some(deadlock_trace transitions (List.rev markings))
   with Invalid_witness -> None in
 let solve (component:Problem_graph.component) =
   let filename=Filename.temp_file "mcc-request-component" ".pnml" in
   let run ()=Fun.protect ~finally:(fun()->Sys.remove filename)(fun()->
     write_component_pnml filename component.net;
     run_component filename None {config with Config.requests_ast=false}) in
   let result=match run () with
     | result -> Some result
     | exception ((Error(Timeout,_) | Adaptive_error(Timeout,_,_)) as exn) -> raise exn
     | exception (Error _ | Adaptive_error _ | Out_of_memory) -> None in
   Gc.full_major();Robdds.C68MT.collect();result in
 let rec visit index paths profiles =
   check();
   if index=component_count then
     Option.bind paths (fun paths->
       Option.bind (replay (List.concat(List.rev paths))) (fun trace->
         answer profiles (`Assoc["kind",`String "independent_deadlock"]) trace true))
   else match solve product.children.(index) with
   | None -> visit (index+1) None profiles
   | Some result ->
     let verdict=member "verdicts" result |> member "deadlock" in
     let profile=`Assoc["component",`Int index;"deadlock",verdict;
       "variables",member "variables" result;"timings",member "timings" result] in
     let profiles=profile::profiles in
     match verdict with
     | `Bool false->
       answer profiles (`Assoc["kind",`String "deadlock_free_component";"component",`Int index])
         `Null false
     | `Bool true->
       let paths=Option.bind paths (fun paths->
         match member "trace" result with
         | `Assoc fields->
           (match List.assoc_opt "transitions" fields with
            | Some (`List transitions)->
              (try Some(List.map to_string transitions::paths) with Type_error _ -> None)
            | _->None)
         | _->None) in
       visit (index+1) paths profiles
     | _->visit (index+1) None profiles in
 visit 0 (Some []) []

let solve_independent_upper_bounds ~check ~run_component (config:Config.t)
    (product:Problem_graph.decomposition) properties =
 let open Yojson.Safe.Util in
 try
   let bounds=Property.bounds properties in
   let profiles=ref [] in
   let component_bounds=Array.map(fun (component:Problem_graph.component)->
     check();
     let selected=List.filter_map(fun (id,places)->
       let local=List.filter(fun place->Array.exists(fun (candidate:Petri.place)->candidate.id=place)
         component.net.places)places in
       if local=[] then None else Some(id,local))bounds in
     if selected=[] then [] else begin
       let property_path=Filename.temp_file "mcc-request-properties" ".xml" in
       let net_path=Filename.temp_file "mcc-request-component" ".pnml" in
       Fun.protect ~finally:(fun()->List.iter(fun path->try Sys.remove path with _->())[property_path;net_path]) (fun()->
         write_component_pnml net_path component.net;
         let ch=open_out_bin property_path in
         Fun.protect ~finally:(fun()->close_out_noerr ch) (fun()->
           output_string ch "<property-set>";
           List.iter(fun(id,places)->
             Printf.fprintf ch "<property><id>%s</id><formula><place-bound>" (xml_escape id);
             List.iter(fun place->Printf.fprintf ch "<place>%s</place>" (xml_escape place))places;
             output_string ch "</place-bound></formula></property>")selected;
           output_string ch "</property-set>");
         let result=run_component net_path (Some property_path)
           {config with requests_ast=false;exam="UpperBounds"} in
         Gc.full_major();Robdds.C68MT.collect();
         profiles:=`Assoc["component",`Int component.id;"properties",`Int(List.length selected);
           "variables",member "variables" result;"timings",member "timings" result]::!profiles;
         List.map(fun(id,_)->id,(result |> member "verdicts" |> member id |> to_string |> Z.of_string))selected)
     end)product.children in
   let verdicts=List.map(fun(id,_)->
     let value=Array.fold_left(fun total component->
       Z.add total (Option.value ~default:Z.zero (List.assoc_opt id component)))Z.zero component_bounds in
     Property_result.publish (id,`String(Z.to_string value)))bounds in
   Some(`Assoc["implementation",`String "independent_components";
     "states",`Null;"deadlocks",`Null;"verdicts",`Assoc verdicts;
     "reachability_complete",`Bool false;"variables",`Int 0;"nodes",`Null;"trace",`Null;
     "counting",`Null;"native_stats",`Null;"native_peak_bytes",`Null;
     "components",`Int(Array.length product.children);
     "component_profiles",`List(List.rev !profiles)])
 with
 | Status.Error _ | Failure _ -> None
 | Out_of_memory -> Gc.full_major();Robdds.C68MT.collect();None

let xml_element ch tag body =
 Printf.fprintf ch "<%s>" tag;
 body();
 Printf.fprintf ch "</%s>" tag

let xml_value ch tag value =
 xml_element ch tag (fun()->output_string ch (xml_escape value))

let rec write_request_integer ch term =
 let operand=write_request_integer ch in
 let terms tag xs=xml_element ch tag (fun()->List.iter operand xs) in
 match term with
 | Property.Constant value->xml_value ch "integer-constant" (Z.to_string value)
 | Property.Tokens places->
   xml_element ch "tokens-count" (fun()->List.iter (xml_value ch "place") places)
 | Property.Sum xs->terms "integer-sum" xs
 | Property.Product xs->terms "integer-product" xs
 | Property.Difference(left,right)->terms "integer-difference" [left;right]

let rec write_request_formula ch formula =
 let operand=write_request_formula ch in
 let compound tag xs=xml_element ch tag (fun()->List.iter operand xs) in
 let quantified quantifier operator formula =
   xml_element ch quantifier (fun()->compound operator [formula]) in
 let until quantifier before reach =
   xml_element ch quantifier (fun()->xml_element ch "until" (fun()->
     compound "before" [before];compound "reach" [reach])) in
 match formula with
 | Property.True->output_string ch "<true/>"
 | Property.False->output_string ch "<false/>"
 | Property.Deadlock->output_string ch "<deadlock/>"
 | Property.Fireable ids->
   xml_element ch "is-fireable" (fun()->List.iter (xml_value ch "transition") ids)
 | Property.Le(left,right)->xml_element ch "integer-le" (fun()->
   write_request_integer ch left;write_request_integer ch right)
 | Property.Neg f->compound "negation" [f]
 | Property.And fs->compound "conjunction" fs
 | Property.Or fs->compound "disjunction" fs
 | Property.EX f->quantified "exists-path" "next" f
 | Property.AX f->quantified "all-paths" "next" f
 | Property.EF f->quantified "exists-path" "finally" f
 | Property.AF f->quantified "all-paths" "finally" f
 | Property.EG f->quantified "exists-path" "globally" f
 | Property.AG f->quantified "all-paths" "globally" f
 | Property.EU(before,reach)->until "exists-path" before reach
 | Property.AU(before,reach)->until "all-paths" before reach

let write_request_properties path properties =
   let ch=open_out path in
   Fun.protect ~finally:(fun()->close_out ch)(fun()->
     output_string ch "<property-set>";
     List.iter(fun (property:Property.t)->
       xml_element ch "property" (fun()->
         xml_value ch "id" property.id;
         xml_element ch "formula" (fun()->write_request_formula ch property.formula)))properties;
     output_string ch "</property-set>")

let with_request_properties properties run =
 let path=Filename.temp_file "mcc-request-properties" ".xml" in
 Fun.protect ~finally:(fun()->Sys.remove path)(fun()->
   write_request_properties path properties;
   run path)

let ltl_worker_status ~id ~generation result =
 let open Yojson.Safe.Util in
 let message=match member "message" result with `String message->message | _->"invalid isolated LTL result" in
 match member "status" result with
 | `String "SOLVED" when member "generation" result=`Int generation && member "id" result=`String id->
   let solved=member "result" result in
   (match member "verdicts" solved with
    | `Assoc [key,`Bool answer] when key=id->
      let trace=if answer then `Null else
        match member "ltl" solved with
        | `Assoc _ as ltl->
          (match member "counterexamples" ltl with `Assoc traces->
            List.assoc_opt id traces |> Option.value ~default:`Null | _->`Null)
        | _->`Null in
      Result.Ok(answer,trace)
    | _->Result.Error(Ltl_isolation.Error message))
 | `String "TIMEOUT"->Result.Error Ltl_isolation.Time
 | `String "OUT_OF_MEMORY"->Result.Error Ltl_isolation.Memory
 | `String "UNSUPPORTED" when member "variable_limit" result=`Bool true->
   Result.Error(Ltl_isolation.Variable_limit message)
 | `String "UNSUPPORTED"->Result.Error(Ltl_isolation.Unsupported message)
 | _->Result.Error(Ltl_isolation.Error message)

let run_temporal_worker ~executable ~check ~until ~memory ~directory ?on_progress
    ?(cooperative_ctl=false)
    ~id ~generation ~invariants ~bounds ~config net properties =
 let file name=Filename.concat directory name in
 let model=file "model.pnml" and job=file "job.json" in
 write_component_pnml model net;
 let invariants=List.mapi(fun i formula->Property.{id="invariant-"^string_of_int i;formula})invariants in
 let bounds=List.map(fun (id,n)->id,`String(Z.to_string n))bounds in
 let queries=file "query.xml" and predicates=file "invariants.xml" in
 write_request_properties queries properties;
 write_request_properties predicates invariants;
 let config={config with Config.timeout=max 0.001 (until-.Unix.gettimeofday()-.0.2);
   memory=string_of_int(memory/10*7);focus_property=None} in
 Yojson.Safe.to_file job (`Assoc["id",`String id;"generation",`Int generation;
   "model",`String model;"properties",`String queries;"invariants",`String predicates;
   "bounds",`Assoc bounds;"config",Config.to_json config;"cooperative_ctl",`Bool cooperative_ctl]);
 Ltl_isolation.supervise ~check ~deadline:until ~memory ~directory ?on_progress
   [executable;"--ltl-worker";job]

let isolated_ltl ~executable ~check ~start ~progress ~guard_seeds
    ?(certified_predicates=[]) ?(certified_bounds=[]) ?variable_fallback ?(ctl_plan=[])
    (config:Config.t) (net:Petri.t) input initial_answers =
 let ctl=List.mem config.exam ["CTLCardinality";"CTLFireability"] in
 let logic=if ctl then "ctl" else "ltl" in
 let facts=Reachability_feedback.create net in
 List.iter(fun predicate->Reachability_feedback.forbid facts (Property.Neg predicate))certified_predicates;
 let place=Property.place_lookup net in
 List.iter(fun (id,cap)->
   try ignore(place id);
     Reachability_feedback.forbid facts (Property.Le(Property.Constant(Z.succ cap),Property.Tokens[id]))
   with Error(Invalid_input,_)->())certified_bounds;
 let known=Hashtbl.create 8 and answers=Hashtbl.create (List.length input) in
 let original=Hashtbl.create (List.length input) in
 List.iter(fun (p:Property.t)->Hashtbl.add original p.id p)input;
 let generation=ref 0 in
 let record id answer =
   let p=Hashtbl.find original id in
   if not(Hashtbl.mem answers id) then begin
     Hashtbl.add answers id answer;
     Progress.verdict(id,`Bool answer);
     let remember condition =
       if Hashtbl.mem known condition then false else begin
         Hashtbl.add known condition ();incr generation;true
       end in
     if ctl then begin
       match Early_proofs.target p.formula with
       | Some(goal,witness_answer,false) when answer<>witness_answer->
         if remember (Property.Neg goal) then Reachability_feedback.forbid facts goal
       | _->()
     end else Reachability_feedback.learn_ltl facts p.formula answer ~remember
   end in
 List.iter(fun (id,value)->match value with `Bool answer->record id answer | _->assert false)initial_answers;
 let pending ()=List.filter_map(fun (p:Property.t)->
   if Hashtbl.mem answers p.id then None else Some p.id)input in
 let static_formulas=Hashtbl.create 16 in
 if config.reduction="structural" && pending ()<>[] then begin
   let exception Expired in
   let deadline=Unix.gettimeofday()+.min 5. (max 0. (start+.config.timeout-.Unix.gettimeofday())*.0.02) in
   let check_probe ()=check();if Unix.gettimeofday()>=deadline then raise Expired in
   (try
      let reduction=Reduction.analyze ~check:check_probe ~guard_seeds net config in
      let simplify=Property.simplify_reachable ~ctl ~certify_monotone:true ~check:check_probe net reduction in
      let dead=ref 0 in
      Array.iteri(fun i (event:Petri.transition)->
        check_probe();
        if (Reduction.disabled_transitions reduction).(i) then begin
          incr dead;
          Reachability_feedback.forbid facts (Property.Fireable[event.id])
        end)net.transitions;
      Array.iteri(fun i value->
        check_probe();
        Option.iter(fun tokens->
          let id=net.places.(i).id in
          let place=Property.Tokens[id] in
          Reachability_feedback.forbid facts (Property.Le(Property.Constant(Z.succ tokens),place));
          if Z.sign tokens>0 then
            Reachability_feedback.forbid facts (Property.Le(place,Property.Constant(Z.pred tokens))))value
      )(Reduction.constants reduction);
      List.iter(fun id->
        let p=Hashtbl.find original id in
        let formula=simplify p.formula in
        if formula<>p.formula then Hashtbl.add static_formulas id formula)(pending ());
      Progress.write (logic^"-structural-facts.json") (`Assoc[
        "rewritten_formulas",`Int(Hashtbl.length static_formulas);
        "disabled_transitions",`Int !dead;
        "positive_marking_sums",`Int(List.length (Reduction.marking_sums reduction))])
    with Expired->())
 end;
 let reduced=ref net and rewritten=Hashtbl.create 16 and rewrite_fact=ref Fun.id in
 let prepared=ref (-1) in
 let rec refresh () =
   if !prepared<> !generation then begin
     check();prepared:= !generation;
     let model,rewrite=match Reachability_feedback.reduce ~check facts with
       | None->net,Property.simplify_ctl ~check Fun.id
       | Some(model,rewrite,_)->model,rewrite in
     reduced:=model;rewrite_fact:=rewrite;
     List.iter(fun id->
       let p=Hashtbl.find original id in
       let source=Option.value ~default:p.formula (Hashtbl.find_opt static_formulas id) in
       let formula=rewrite (Reachability_feedback.simplify facts source) in
       match formula with
       | Property.True->record id true
       | Property.False->record id false
       | formula->Hashtbl.replace rewritten id {p with formula})(pending ());
     refresh ()
   end in
 let started=Unix.gettimeofday() in
 let filename=if ctl then "ctl-isolated-profile.json" else "ltl-profile.json" in
 let profile=Progress.create ~filename ~started:start () in
 let history=ref [] in
 let save current =
   history:=current::List.take (min 127 (List.length !history)) !history;
   profile ~details:["current",current;"attempts",`List(List.rev !history)]
     "properties" (Some(logic^"_isolated_schedule")) in
 let memory=Config.memory_bytes config.memory in
 let fallback_attempted=ref false in
 let quotients=ref None in
 let ctl_quotient version property =
   if not ctl then None else
   let plans=match !quotients with
     | Some (key,plans) when key=version->plans
     | _->
       let exception Expired in
       let deadline=Unix.gettimeofday()+.min 3. (config.timeout*.0.02) in
       let check_probe ()=check();if Unix.gettimeofday()>=deadline then raise Expired in
       let queries=List.map(Hashtbl.find rewritten)(pending ()) in
       let groups=
         if version=0 && !reduced==net && ctl_plan<>[] then
           List.map(fun (quotient,planned)->
             let mapped=List.filter_map(fun (p:Property.t)->
               if Hashtbl.mem answers p.id then None else
               match Population.map_properties ~check quotient [Hashtbl.find rewritten p.id] with
               | Some [p]->Some p | _->None)planned in
             quotient,mapped)ctl_plan
         else try Population.ctl_plan ~check:check_probe ~cardinality:(config.exam="CTLCardinality")
           !reduced queries with Expired->[] in
       let plans=Hashtbl.create (List.length queries) in
       List.iter(fun (q,mapped)->List.iter(fun (p:Property.t)->
         if not(Hashtbl.mem plans p.id) then Hashtbl.add plans p.id (q,p))mapped)groups;
       quotients:=Some(version,plans);
       plans in
   Hashtbl.find_opt plans property.Property.id in
 let reuse_trace trace =
   let open Yojson.Safe.Util in
   if not ctl && trace<>`Null then begin
     let until=Unix.gettimeofday()+.0.5 in
     let check_replay ()=check();if Unix.gettimeofday()>=until then raise Early_proofs.Budget in
     try
       let loop=member "loop_start" trace |> to_int in
       let firings=member "steps" trace |> to_list |> List.map(fun step->
         match member "transition" step with
         | `Null->None | name->Some(to_string name)) in
       Option.iter(fun markings->
         List.iter(fun id->
           if not(Early_proofs.ltl_holds ~check:check_replay net markings loop (Hashtbl.find original id).formula)
           then record id false)(pending ()))
         (Early_proofs.replay_ltl_cycle ~check:check_replay net ~loop firings)
     with Early_proofs.Budget | Type_error _->()
   end in
 let context_certificates quotient =
   let invariants=Reachability_feedback.invariants facts !rewrite_fact in
   let bounds=Reachability_feedback.certified_bounds facts
     |> List.filter(fun (id,_)->Array.exists(fun (p:Petri.place)->p.id=id)(!reduced).places) in
   match quotient with
   | None->invariants,bounds
   | Some q->Population.map_predicates ~check q invariants,Population.map_bounds ~check q bounds in
 let attempt ~round ~generation:version ~until id =
   let started=Unix.gettimeofday() in
   let property=Hashtbl.find rewritten id in
   let quotient=ctl_quotient version property in
   let quotient_details=match quotient with
     | None->[]
     | Some (q,_)->["quotient",`Assoc[
       "source_places",`Int(Array.length (!reduced).places);
       "source_transitions",`Int(Array.length (!reduced).transitions);
       "places",`Int(Array.length q.Population.net.places);
       "transitions",`Int(Array.length q.net.transitions)]] in
   let common=["id",`String id;"round",`Int round;"generation",`Int version;
     "budget_seconds",`Float(until-.started)] @ quotient_details in
   progress ~details:common "properties" (Some(logic^"_isolated "^id));
   save(`Assoc(("event",`String "start")::common));
   let outcome,worker=Ltl_isolation.with_directory(fun directory->
     let file name=Filename.concat directory name in
     let selected,task=match quotient with
       | None-> !reduced,property
       | Some(q,mapped)->q.Population.net,mapped in
     let invariants,bounds=context_certificates (Option.map fst quotient) in
     let response=match run_temporal_worker ~executable ~check ~until ~memory ~directory
       ~id ~generation:version ~invariants ~bounds ~config selected [task] with
       | Result.Error failure->Result.Error failure
       | Result.Ok status->
         (try
            let result=Yojson.Safe.from_file (file "stdout") in
            (match status,ltl_worker_status ~id ~generation:version result with
             | Unix.WEXITED 0,(Result.Ok _ as answer)->answer
             | _,Result.Error failure->Result.Error failure
             | _->Result.Error(Ltl_isolation.Error "isolated solver exited after emitting a verdict"))
          with Sys_error _ | Yojson.Json_error _ | Yojson.Safe.Util.Type_error _->
            Result.Error(Ltl_isolation.Error "isolated LTL worker produced no valid result")) in
     let order=try
       let open Yojson.Safe.Util in
       match Yojson.Safe.from_file(file "auto-strategy-history.json") with
       | `List (entry::_)->member "variable_order" (member "layout" (member "encoding_analysis" entry))
       | _->`Null
     with Sys_error _ | Yojson.Json_error _ | Yojson.Safe.Util.Type_error _->`Null in
     let artifact name =
       try Yojson.Safe.from_file(file name)
       with Sys_error _ | Yojson.Json_error _->`Null in
     let certificates=[
       "certified_domain",artifact "certified-domain.json";
       "certified_domain_application",artifact "certified-domain-application.json"] in
     let worker=try
       let state=Yojson.Safe.from_file(file "ltl-profile.json") in
       let open Yojson.Safe.Util in
       `Assoc(["current",member "current" state;"preparation",member "preparation" state;"variable_order",order] @ certificates)
     with Sys_error _ | Yojson.Json_error _->
       (try
          let state=Yojson.Safe.from_file(file "progress.json") in
          let open Yojson.Safe.Util in
          `Assoc(["phase",member "phase" state;"step",member "step" state;
            "variables",member "variables" state;"variable_order",order] @ certificates)
        with Sys_error _ | Yojson.Json_error _->`Assoc certificates) in
     response,worker) in
   let status,reason=match outcome with
     | Result.Ok _->"solved",[]
     | Result.Error Ltl_isolation.Time->"time",[]
     | Result.Error Ltl_isolation.Memory->"memory",[]
     | Result.Error(Ltl_isolation.Variable_limit message)->"variable_limit",["message",`String message]
     | Result.Error(Ltl_isolation.Unsupported message)->"unsupported",["message",`String message]
     | Result.Error(Ltl_isolation.Error message)->"error",["message",`String message] in
   Option.iter(fun (answer,trace)->record id answer;reuse_trace trace;refresh())(Result.to_option outcome);
   save(`Assoc(["event",`String status;"seconds",`Float(Unix.gettimeofday()-.started);
     "worker",worker] @ reason @ common));
   (match outcome,quotient,variable_fallback with
    | Result.Error(Ltl_isolation.Variable_limit message),None,Some fallback when not !fallback_attempted->
      fallback_attempted:=true;
      let ids=pending () and rejected=Error(Variable_limit,message) in
      progress ~details:["id",`String id;"message",`String message] "prepare" (Some "isolated_variable_limit_fallback");
      (try
         let open Yojson.Safe.Util in
         let result=fallback (Some ids) rejected in
         List.iter(fun (id,value)->
           if List.mem id ids then record id (to_bool value))(member "verdicts" result |>to_assoc);
         refresh ()
       with Error((Variable_limit | Unsupported),_) | Adaptive_error((Variable_limit | Unsupported),_,_)->())
    | _->());
   match outcome with Result.Ok _->None | Result.Error failure->Some failure in
 refresh();
 Option.iter(fun id->
   if not(Hashtbl.mem original id) then fail Invalid_input ("unknown focus property "^id);
   if List.mem id (pending ()) then
     let now=Unix.gettimeofday() in
     let until=min (start+.config.timeout) (now+.600.) in
     ignore(attempt ~round:0 ~generation:!generation ~until id))config.focus_property;
 (* A context owns its ROBDD manager and runs the existing property scheduler
    inside one isolated process. Only compatible queries share that process.
    Refresh the certified model between contexts, after publishing any new verdicts. *)
 let contexts ids =
   let select id =
     let property=Hashtbl.find rewritten id in
     match ctl_quotient !generation property with
     | None->None,property
     | Some (q,mapped)->Some q,mapped in
   let rec group = function
     | []->[]
     | (quotient,first)::rest->
       let same,others=List.partition(fun (peer,_)->Option.equal (==) quotient peer)rest in
       (quotient,first::List.map snd same)::group others in
   group (List.map select ids) in
 let deadline=start+.config.timeout in
 let shared_timeouts=Hashtbl.create 16 in
 let solve_context ~until quotient queries =
   let version= !generation and started=Unix.gettimeofday() in
   let ids=List.map(fun (p:Property.t)->p.id)queries in
   let selected=Option.fold ~none:!reduced ~some:(fun q->q.Population.net)quotient in
   let invariants,bounds=context_certificates quotient in
   let details=["ids",`List(List.map(fun id->`String id)ids);"generation",`Int version;
     "places",`Int(Array.length selected.places);
     "transitions",`Int(Array.length selected.transitions);
     "budget_seconds",`Float(until-.started)] in
   progress ~details "properties" (Some(logic^"_shared_context"));
   save(`Assoc(("event",`String "context_start")::details));
   let outcome,worker=Ltl_isolation.with_directory(fun directory->
     let open Yojson.Safe.Util in
     let read name =
       try Yojson.Safe.from_file(Filename.concat directory name)
       with Sys_error _ | Yojson.Json_error _->`Null in
     let accept result =
       match member "result" result with
       | `Assoc fields->
         (match List.assoc_opt "verdicts" fields with
          | Some(`Assoc verdicts)->
            List.iter(function id,`Bool answer when List.mem id ids->record id answer | _->())verdicts
          | _->())
       | _->() in
     let profile_fields name fields =
       match read name with
       | `Assoc entries->List.filter(fun (key,_)->List.mem key fields)entries
       | _->[] in
     let worker_profile ()=`Assoc(
       profile_fields "progress.json" ["phase";"step";"variables";"fixedpoint_operator";
         "fixedpoint_iteration";"fixedpoint_resolution";"fixedpoint_resumes"] @
       profile_fields "ltl-profile.json" ["current";"completed";"recovery"]) in
     let collect ()=match read "partial-result.json" with
       | `Assoc _ as result->accept result
       | _->() in
     let next_profile=ref started in
     let on_progress ()=
       collect ();
       let now=Unix.gettimeofday() in
       if now>= !next_profile then begin
         next_profile:=now+.5.;
         let current=`Assoc(["event",`String "context_running";"worker",worker_profile ()]@details) in
         profile ~details:["current",current;"attempts",`List(List.rev !history)]
           "properties" (Some(logic^"_isolated_schedule"))
       end in
     let cooperative_ctl=ctl && Option.is_none quotient && List.length queries>1 in
     let worker=run_temporal_worker ~executable ~check ~until ~memory ~directory ~on_progress ~cooperative_ctl
       ~id:"shared-context" ~generation:version ~invariants ~bounds ~config selected queries in
     collect ();
     let result=match read "stdout" with `Assoc _ as result->result | _->`Assoc [] in
     let outcome=match worker with
       | Result.Error Ltl_isolation.Time->"time"
       | Result.Error Ltl_isolation.Memory->"memory"
       | Result.Ok(Unix.WEXITED 0) when member "status" result=`String "SOLVED" &&
            member "id" result=`String "shared-context" && member "generation" result=`Int version->
         accept result;
         (match member "result" result |> member "ltl" with
          | `Assoc _ as ltl->
            (match member "counterexamples" ltl with
             | `Assoc traces->List.iter(fun (id,trace)->if List.mem id ids then reuse_trace trace)traces
             | _->())
          | _->());
         if List.for_all(Hashtbl.mem answers)ids then "solved" else "error"
       | Result.Ok _->
         (match member "status" result with
          | `String "TIMEOUT" when Unix.gettimeofday()>=until-.0.5->"time"
          | `String "OUT_OF_MEMORY"->"memory"
          | `String "UNSUPPORTED"->"unsupported"
          | _->"error")
       | Result.Error _->"error" in
     outcome,worker_profile ()) in
   let solved,unsolved=List.partition(Hashtbl.mem answers)ids in
   save(`Assoc(["event",`String "context_finished";"outcome",`String outcome;
     "seconds",`Float(Unix.gettimeofday()-.started);
     "solved",`List(List.map(fun id->`String id)solved);"worker",worker]@details));
   if outcome="time" then List.iter(fun id->Hashtbl.replace shared_timeouts id ())unsolved;
   refresh () in
 let rec solve_contexts ids =
   check();
   let remaining=List.filter(fun id->not(Hashtbl.mem answers id))ids in
   let now=Unix.gettimeofday() in
   if now+.0.05<deadline then match contexts remaining with
   | []->()
   | (quotient,queries)::_->
     let selected=List.map(fun (p:Property.t)->p.id)queries in
     let share=(deadline-.now)*.float_of_int(List.length queries)/.float_of_int(List.length remaining) in
     solve_context ~until:(now+.share) quotient queries;
     solve_contexts (List.filter(fun id->not(List.mem id selected))remaining) in
 let waiting=pending () in
 if List.exists(fun (_,queries)->List.length queries>1)(contexts waiting) then solve_contexts waiting;
 let missed=Ltl_isolation.schedule ~check ~deadline
   ~generation:(fun()-> !generation)
   ~pending:(fun()->List.filter(fun id->not(Hashtbl.mem shared_timeouts id))(pending ())) ~attempt in
 let missed=missed @ List.filter_map(fun id->
   if Hashtbl.mem shared_timeouts id then Some(id,Ltl_isolation.Time) else None)(pending ()) in
 if missed<>[] then begin
   match List.find_map(function _,Ltl_isolation.Error msg->Some msg | _->None)missed with
   | Some msg->fail Internal_error msg
   | None->
     if List.exists(fun (_,reason)->reason=Ltl_isolation.Time)missed then
       fail Timeout ("isolated "^logic^" property time budget exhausted")
     else if List.exists(fun (_,reason)->reason=Ltl_isolation.Memory)missed then
       fail Out_of_memory ("isolated "^logic^" property memory budget exhausted")
     else
       match List.find_map(function id,Ltl_isolation.Variable_limit msg->Some(id,msg) | _->None)missed with
       | Some(id,msg)->fail Variable_limit (id^": "^msg)
       | None->
         let id,message=List.find_map(function id,Ltl_isolation.Unsupported msg->Some(id,msg) | _->None)missed
           |>Option.get in
         fail Unsupported (id^": "^message)
 end;
 `Assoc["implementation",`String ("isolated_"^logic);
   "states",`Null;"deadlocks",`Null;"variables",`Null;"nodes",`Null;"reachability_complete",`Bool false;
   "verdicts",`Assoc(List.map(fun (p:Property.t)->p.id,`Bool(Hashtbl.find answers p.id))input);
   "timings",`Assoc["properties",`Float(Unix.gettimeofday()-.started)]]

let component_predicate (product:Problem_graph.decomposition) =
 match product.disabled_transitions with
 | [] -> Fun.id
 | disabled ->
   let ids=Petri_reduction.Engine.index (List.map(fun id->id,())disabled) in
   let rec rewrite = function
     | Property.Fireable transitions->
       (match List.filter(fun id->not(Hashtbl.mem ids id))transitions with
        | [] -> Property.False
        | live -> Property.Fireable live)
     | Property.Neg formula->
       (match rewrite formula with
        | Property.True -> Property.False
        | Property.False -> Property.True
        | formula -> Property.Neg formula)
     | Property.And formulas->Property.And(List.map rewrite formulas)
     | Property.Or formulas->Property.Or(List.map rewrite formulas)
     | formula->formula in
   rewrite

let request_predicate_components (product:Problem_graph.decomposition) formula =
 let support=ref [] and valid=ref true in
 let add component=support:=component::!support in
 let rec integer = function
   | Property.Constant _->()
   | Property.Tokens ids->List.iter(fun id->
       let found=Array.find_map(fun (component:Problem_graph.component)->
         if Array.exists(fun (place:Petri.place)->place.Petri.id=id)component.net.places then Some component.id else None)product.children in
       match found with Some c->add c | None->valid:=false)ids
   | Property.Sum xs | Property.Product xs->List.iter integer xs
   | Property.Difference(a,b)->integer a;integer b in
 let rec visit = function
   | Property.True | Property.False->()
   | Property.Fireable ids->List.iter(fun id->
       let found=Array.find_map(fun (component:Problem_graph.component)->
         if Array.exists(fun (transition:Petri.transition)->transition.Petri.id=id)component.net.transitions then Some component.id else None)product.children in
       match found with Some c->add c | None->valid:=false)ids
   | Property.Le(a,b)->integer a;integer b
   | Property.Neg f->visit f
   | Property.And fs | Property.Or fs->List.iter visit fs
   | _->valid:=false in
 visit formula;
 let components=List.sort_uniq Int.compare !support in
 if !valid then Some components else None

let request_predicate_component product formula =
 match request_predicate_components product formula with Some [component]->Some component | _->None

type local_query = {
  component : int;
  formula : Property.formula;
  mutable answer : bool option;
}

type factored_local_query =
  | Local_constant of bool
  | Local_leaf of local_query
  | Local_all of factored_local_query list
  | Local_any of factored_local_query list

type component_verdicts = {
  input : Property.t list;
  remaining : Property.t list;
  verdicts : (string * Yojson.Safe.t) list;
  component_count : int;
  profiles : Yojson.Safe.t list;
}

let solve_independent_reachability ~start ~check ~run_component ~marking_only (config:Config.t)
    (product:Problem_graph.decomposition) properties =
 let open Yojson.Safe.Util in
 let input=Property.load properties in
 let rewrite=component_predicate product in
 let additive =
   let deadline=Unix.gettimeofday()+.min 12. (config.timeout*.0.04) in
   let names=lazy(
     let names=Hashtbl.create 32 in
     Array.iter(fun (c:Problem_graph.component)->
       Array.iteri(fun i (p:Petri.place)->Hashtbl.add names p.id c.original_places.(i))c.net.places)
       product.children;
     names) in
   let summarize ~check i terms =
     let c=product.children.(i) in
     let local=Hashtbl.create (Array.length c.original_places) in
     Array.iteri(fun i p->Hashtbl.add local p i)c.original_places;
     let terms=Array.map(List.map(fun (p,w)->Hashtbl.find local p,w))terms in
     Additive_reachability.tuples ~check ~terms ~tokens:Array.get ~initial:(Petri.initial c.net)
       ~successors:(fun marking emit->
         Array.iter(fun tr->check();if Petri.enabled tr marking then emit(Petri.fire tr marking))c.net.transitions) in
   fun property->
     if not config.auto_strat || Unix.gettimeofday()>=deadline then None else
     Option.bind (Property.cardinality_witness property.Property.formula)(fun (target,answer)->
       Additive_reachability.decide ~check ~deadline
         ~place:(Hashtbl.find (Lazy.force names))
         ~owner:(Array.get product.certificate.place_component) ~summarize target
       |> Option.map(fun reachable->Local_constant(if reachable then answer else not answer))) in
 let leaf component exists target =
   let formula=if exists then Property.EF target else Property.AG target in
   Local_leaf {component;formula;answer=None} in
 let rec factor exists target =
   match target with
   | Property.True -> Some(Local_constant true)
   | Property.False -> Some(Local_constant false)
   | _ ->
   match request_predicate_component product target with
   | Some component -> Some(leaf component exists target)
   | None -> (match exists,target with
     | true,Property.Or formulas when formulas<>[] ->
       let parts=List.filter_map(factor true)formulas in
       if List.length parts=List.length formulas then Some(Local_any parts) else None
     | true,Property.And formulas when formulas<>[] ->
       let groups=Hashtbl.create 4 in
       let valid=List.for_all(fun formula->match request_predicate_component product formula with
         | None->false
         | Some component->
           let group=Option.value ~default:[] (Hashtbl.find_opt groups component) in
           Hashtbl.replace groups component (formula::group);true)formulas in
       if not valid then None else
       let parts=Hashtbl.fold(fun component formulas parts->
         let local=match List.rev formulas with [one]->one|many->Property.And many in
         leaf component true local::parts)groups [] in
       Some(Local_all parts)
     | false,Property.And formulas when formulas<>[] ->
       let parts=List.filter_map(factor false)formulas in
       if List.length parts=List.length formulas then Some(Local_all parts) else None
     | _ -> None) in
 let plans=List.filter_map(fun (property:Property.t)->
   check();
   let plan=match property.formula with
     | Property.EF target->factor true (rewrite target)
     | Property.AG target->factor false (rewrite target)
     | _->None in
   let plan=match plan with Some _->plan | None->additive property in
   Option.map(fun plan->property.id,plan)plan)input in
 let component_count=Array.length product.children in
 let assigned=Array.make component_count [] in
 let rec assign = function
   | Local_constant _ -> ()
   | Local_leaf query -> assigned.(query.component)<-query::assigned.(query.component)
   | Local_all parts | Local_any parts -> List.iter assign parts in
 List.iter(fun (_,plan)->assign plan)plans;
 let rec evaluate = function
   | Local_constant value -> Some value
   | Local_leaf query -> query.answer
   | Local_all parts -> combine false parts
   | Local_any parts -> combine true parts
 and combine decisive parts =
   let rec loop incomplete = function
     | [] -> if incomplete then None else Some(not decisive)
     | part::rest -> match evaluate part with
       | Some value when value=decisive -> Some value
       | Some _ -> loop incomplete rest
       | None -> loop true rest in
   loop false parts in
 let resolved=Hashtbl.create (List.length plans) and pending=ref plans and profiles=ref [] in
 let publish () =
   pending:=List.filter(fun (id,plan)->match evaluate plan with
     | None -> true
     | Some answer ->
       let value=`Bool answer in
       Progress.verdict (id,value);
       Hashtbl.add resolved id value;
       false) !pending in
 publish ();
 Array.iteri(fun component queries->
   if queries<>[] && !pending<>[] then begin
     check();
     let queries=List.rev queries in
     let solve () =
       let requests=List.mapi(fun i (query:local_query)->
         {Property.id=string_of_int i;formula=query.formula}) queries in
       let net_path=Filename.temp_file "mcc-request-component" ".pnml" in
       Fun.protect ~finally:(fun()->Sys.remove net_path)(fun()->
         write_component_pnml net_path product.children.(component).net;
         with_request_properties requests (fun path->
           run_component net_path (Some path) {config with requests_ast=false})) in
     (match solve () with
      | result->
        profiles:=`Assoc["component",`Int component;"properties",`Int(List.length queries);
          "variables",member "variables" result;"timings",member "timings" result]::!profiles;
        (match member "verdicts" result with
         | `Assoc verdicts->
           List.iteri(fun i query->match List.assoc_opt (string_of_int i) verdicts with
             | Some(`Bool value) -> query.answer<-Some value
             | _ -> ()) queries;
           publish ()
         | _->())
      | exception ((Status.Error(Timeout,_) | Adaptive_error(Timeout,_,_)) as exn) -> raise exn
      | exception (Out_of_memory | Status.Error _ | Adaptive_error _ | Failure _ | Invalid_argument _) -> ());
     Gc.full_major();Robdds.C68MT.collect()
   end)assigned;
 if marking_only then begin
   let by_support=Hashtbl.create 16 in
   List.iter(fun (property:Property.t)->
     if not(Hashtbl.mem resolved property.id) then
       match property.formula with
       | Property.EF target | Property.AG target ->
         (match request_predicate_components product target with
          | Some (_::_ as components) when List.length components<component_count ->
            let previous=Option.value ~default:[] (Hashtbl.find_opt by_support components) in
            Hashtbl.replace by_support components (property::previous)
          | _->())
       | _->())input;
   let projections=Hashtbl.to_seq by_support |> List.of_seq |>
     List.sort(fun (a,_) (b,_)->let size=Int.compare (List.length a) (List.length b) in
       if size=0 then compare a b else size) in
   List.iter(fun (components,queries)->
     check();
     let offset=ref 0 in
     let children=List.map(fun id->product.children.(id).net)components in
     let transitions=List.map(fun child->
       let shift arcs=List.map(fun (place,n)->place+ !offset,n)arcs in
       let transitions=Array.map(fun (tr:Petri.transition)->
         Petri.Arcs.transition tr.id (shift tr.pre) (shift tr.post))child.Petri.transitions in
       offset:= !offset+Array.length child.places;
       transitions)children |> Array.concat in
     let places=Array.concat(List.map(fun child->child.Petri.places)children) in
     let path=Filename.temp_file "mcc-request-projection" ".pnml" in
     Fun.protect ~finally:(fun()->Sys.remove path)(fun()->
       write_component_pnml path Petri.{places;transitions;metadata=[]};
       with_request_properties (List.rev queries) (fun properties->
         let slice=min 15. (config.timeout*.0.03) in
         let timeout=min config.timeout (Unix.gettimeofday()-.start+.slice) in
         let attempt={config with requests_ast=false;timeout} in
         match run_component path (Some properties) attempt with
         | result->
           profiles:=`Assoc["projected_components",`List(List.map(fun c->`Int c)components);
             "properties",`Int(List.length queries);"variables",member "variables" result]::!profiles;
           List.iter(fun (property:Property.t)->
             match result |> member "verdicts" |> member property.id with
             | `Bool _ as value->Progress.verdict(property.id,value);Hashtbl.replace resolved property.id value
             | _->())queries
         | exception (Status.Error _ | Adaptive_error _ | Out_of_memory)->check ()))
   )projections
 end;
 let verdicts,remaining=List.fold_right(fun (property:Property.t) (verdicts,remaining)->
   match Hashtbl.find_opt resolved property.id with
   | Some answer -> (property.id,answer)::verdicts,remaining
   | None -> verdicts,property::remaining)input ([],[]) in
 if verdicts=[] then None else
 Some {input;remaining;verdicts;component_count;profiles=List.rev !profiles}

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
   let slots=if bound_history=[] && Colored_solve.eligible auto then Colored_slots.compile ~check path else None in
   (match slots with
    | Some plan->
      let witnesses=auto.exam="ReachabilityCardinality" &&
        Option.fold ~none:false ~some:(fun path->
            Option.is_some(Colored_solve.cardinality_witnesses auto (Property.load path)))properties in
      `Assoc["status",`String "PREPARED";"auto_strategy_history",`List[Colored_solve.choice ~witnesses auto plan];
                       "proof",Colored_solve.certificate plan]
    | None->
      let direct=if bound_history=[] then Colored_input.direct ~check path auto else None in
      match direct with
      | Some plan->`Assoc["status",`String "PREPARED";"auto_strategy_history",`List[Colored_input.choice auto plan];
                         "proof",Colored_input.proof plan]
      | None->Import.with_pt ?native_unfolder path properties config (fun path properties generic_formula->inspect ~original:false ?properties ?generic_formula path))

module type Bdd = sig
 include Robdds.Intf.S with type var=int
 val and_exists_bounded : work:int -> VarsSet.t -> t -> t -> t option
 val and_exists_assign : VarsSet.t -> t -> t -> t -> t
 val and_exists_assign_except : VarsSet.t -> t -> t -> t -> t -> t
 val restrict_constants : (int * bool) list -> t -> t
  val and_exists_many : VarsSet.t -> t -> t array -> t array
 val with_operation_check : check:(unit -> unit) -> (unit -> 'a) -> 'a
 val intersects : t -> t -> bool
 val save_reached : Symbolic.restart_schema -> t -> t Symbolic.block_checkpoint list -> unit
 val restore_reached : Symbolic.restart_schema -> t option
 val restore_closed : Symbolic.restart_schema -> string list array -> on_root:(int -> int -> t -> unit) -> unit option
 val close_below : level:int -> close:(check:(unit -> unit) -> t -> t) -> t -> (t * int * int) option
end
let native_phase (before:Robdds.C68MT.statistics) (after:Robdds.C68MT.statistics) =
 let i64 n=`Intlit(Int64.to_string n) in
 let segments get stats=Array.fold_left(fun n segment->Int64.add n(get segment))0L stats.Robdds.C68MT.segments in
 let difference get=Int64.sub(get after)(get before) |> i64 in
 let caches=Array.to_list(Array.mapi(fun index name->
   let sum get stats=segments(fun (segment:Robdds.C68MT.segment_stats)->get segment.caches.(index))stats in
   name,`Assoc["hits",difference(sum(fun(c:Robdds.C68MT.cache_stats)->Int64.add c.hits_new c.hits_old));
    "misses",difference(sum(fun(c:Robdds.C68MT.cache_stats)->c.misses));
    "evictions",difference(sum(fun(c:Robdds.C68MT.cache_stats)->c.evictions))]) [|"and";"and_exists";"polarity_flip";"and_exists_flip"|]) in
 let contexts=Array.to_list(Array.mapi(fun i name->
   let context stats=stats.Robdds.C68MT.context_stats.(i) in
   let measure get=difference(fun stats->get (context stats)) in
   name,`Assoc["comparisons",measure(fun c->c.comparisons);
    "changes",measure(fun c->c.changes);"cleared_entries",measure(fun c->c.cleared_entries);
    "clear_ns",measure(fun c->c.clear_ns)]) [|"and_exists";"polarity_flip";"and_exists_flip"|]) in
 let work get stats=Array.fold_left(fun n (w:Robdds.C68MT.worker_stats)->Int64.add n(get w.activity.work))(get stats.Robdds.C68MT.caller_activity.work)stats.worker_stats in
 `Assoc["operations",difference(fun s->s.Robdds.C68MT.operations);
  "nodes_created",difference(segments(fun(s:Robdds.C68MT.segment_stats)->s.insertions));
  "live_nodes_start",i64 before.live_nodes;"live_nodes_end",i64 after.live_nodes;
  "collections",difference(fun s->s.Robdds.C68MT.collections);"gc_ns",difference(fun s->s.Robdds.C68MT.gc_ns);
  "caches",`Assoc caches;"cache_contexts",`Assoc contexts;"detailed_metrics_enabled",`Bool after.metrics_enabled;
  "internal_and_calls",(if after.metrics_enabled then difference(work(fun(w:Robdds.C68MT.work_stats)->w.and_calls)) else `Null);
  "internal_and_exists_calls",(if after.metrics_enabled then difference(work(fun(w:Robdds.C68MT.work_stats)->w.and_exists_calls)) else `Null)]
let initial_reachability_witnesses ~check ~timeout ~on_result net witness formulas =
 let concrete=Property.concrete_predicate net in
 let pending=ref(List.filter_map(fun (p:Property.t)->
   check();
   Option.map(fun (goal,answer)->p.id,concrete goal,answer)(witness p.formula))formulas) in
 let observe marking firing =
   pending:=List.filter(fun (id,holds,answer)->
     check();
     if holds marking then begin on_result id answer firing;false end else true) !pending in
 let initial=Petri.initial net in
 observe initial None;
 let exception Probe_finished in
 let deadline=Unix.gettimeofday()+.timeout in
 let next=Array.copy initial in
 try Array.iter(fun (tr:Petri.transition)->
   if !pending=[] || Unix.gettimeofday()>=deadline then raise Probe_finished;
   check();
   if tr.delta<>[] && Petri.enabled tr initial then begin
     List.iter(fun (place,delta)->next.(place)<-Z.add initial.(place) delta)tr.delta;
     observe next (Some tr.id);
     List.iter(fun (place,_)->next.(place)<-initial.(place))tr.delta
   end)net.transitions
 with Probe_finished->()

let rec run_pt_with_fallback ?properties ?generic_formula ?parse_step
    ?variable_fallback ?net_override ?(seed_predicates=[]) ?(seed_bounds=[])
    ?seed_total
    ?(allow_deadlock_prefix=true)
    ?(start=Unix.gettimeofday()) ?(ltl_worker=false) ?(cooperative_ctl=false)
    ?ltl_executable ?(ltl_invariants=[]) ?(ltl_bounds=[]) path config =
 Config.validate config;
 let progress=Progress.create ~started:start () in
 progress "parse" parse_step;
 let check()=if Unix.gettimeofday()-.start > config.Config.timeout then fail Timeout "solver wall time exceeded" in
 let net=match net_override with Some net->net | None->Pnml.parse path in
 check();
 let parsed=Unix.gettimeofday() in
 let early_enabled=config.auto_strat && config.bounds="certified" && not config.diagnostics in
 let deadlock_prefix=
   if early_enabled && allow_deadlock_prefix && generic_formula=None &&
      config.exam="ReachabilityDeadlock" && config.reduction="structural"
   then Deadlock_proof.forced_prefix ~check net else None in
 match deadlock_prefix with
 | Some prefix->
   let strings ids=`List(List.map(fun id->`String id)ids) in
   let trace ids =
     let transition=Property.transition_lookup net in
     let markings=List.fold_left(fun previous id->
       check();
       let event=transition id and marking=List.hd previous in
       if not(Petri.enabled event marking) then
         fail Internal_error "forced-prefix trace contains a disabled transition";
       Petri.fire event marking::previous)[Petri.initial net]ids in
     if Array.exists(fun event->check();Petri.enabled event (List.hd markings))net.transitions then
       fail Internal_error "forced-prefix trace does not end at a deadlock";
     deadlock_trace ids (List.rev markings) in
   (match prefix with
    | Deadlock_proof.Terminal_prefix ids->
      let proof=`Assoc["kind",`String "forced_deadlock_prefix";"prefix",strings ids] in
      deadlock_result ~implementation:"forced_deadlock_prefix" ~details:[] proof (trace ids) true
    | Deadlock_proof.Repeating_prefix(ids,entry)->
      let proof=`Assoc["kind",`String "forced_cycle";"prefix",strings ids;"loop",`Int entry] in
      deadlock_result ~implementation:"forced_deadlock_prefix" ~details:[] proof `Null false
    | Deadlock_proof.Prefix_suffix(ids,suffix)->
      let details=["prefix",strings ids;
        "removed_places",`Int(Array.length net.places-Array.length suffix.places);
        "removed_transitions",`Int(Array.length net.transitions-Array.length suffix.transitions)] in
      Progress.write "forced-deadlock-prefix.json" (`Assoc details);
      progress ~details "prepare" (Some "forced_deadlock_prefix");
      let result=run_pt_with_fallback ~start ~allow_deadlock_prefix:false
        ~net_override:suffix ?variable_fallback ?ltl_executable path config in
      let open Yojson.Safe.Util in
      let fields=to_assoc result in
      let fields=if member "deadlock" (member "verdicts" result)=`Bool true then
        let suffix_ids=member "trace" result |> member "transitions" |> to_list |> List.map to_string in
        ("trace",trace (ids@suffix_ids))::List.remove_assoc "trace" fields
        else fields in
      `Assoc(("forced_deadlock_prefix",`Assoc details)::fields))
 | None->
 let early_ltl=ref [] in
 let record_state_space_witness net witnesses key value path =
   let certificate=`Assoc["metric",`String key;"value",`String(Z.to_string value);
     "firings",`List(List.map(fun event->`String net.Petri.transitions.(event).id)path)] in
   witnesses:=certificate::!witnesses;
   if Progress.answer_snapshot()<>[] then
     Progress.write "state-space-witnesses.json" (`List(List.rev !witnesses)) in
 let solve ?sum_cap ?(certified_predicates=[]) ?(state_space_metrics=[]) ?(state_space_evidence=[])
     solved_net certified_bounds properties prefiltered_ids =
 let paired_model=if solved_net==net && net_override=None then paired_colored_model path else None in
 let net=solved_net in
 let short_quasi_liveness=
   config.auto_strat && config.exam="QuasiLiveness" && config.bounds="certified"
   && not config.diagnostics && generic_formula=None && begin
     progress "properties" (Some "short_quasi_liveness_witnesses");
     Explicit.short_quasi_liveness ~check ~timeout:(min 5. (config.timeout*.0.05)) net
   end in
 if short_quasi_liveness then begin
   let verdict="QuasiLiveness",`Bool true in
   Progress.verdict verdict;
   `Assoc["implementation",`String "short_quasi_liveness_witnesses";
     "states",`Null;"deadlocks",`Null;"nodes",`Null;"trace",`Null;
     "variables",`Int 0;"reachability_complete",`Bool false;"verdicts",`Assoc[verdict];
     "proof",`Assoc["kind",`String "bounded_initial_firing_witnesses";
       "maximum_prefix_length",`Int 2;"transitions",`Int(Array.length net.transitions)];
     "timings",`Assoc["parse",`Float(parsed-.start);
       "properties",`Float(Unix.gettimeofday()-.parsed)]]
 end else
 let component_deadlock=config.exam="ReachabilityDeadlock" && config.requests_ast
   && not config.diagnostics && generic_formula=None && (config.auto_strat || config.strategy<>"explicit") in
 let always_enabled=if component_deadlock then Array.find_opt(fun (tr:Petri.transition)->
   check();tr.pre=[] && tr.post=[])net.transitions else None in
 let early_deadlock=if early_enabled && generic_formula=None && config.exam="ReachabilityDeadlock"
     && Option.is_none always_enabled then begin
   progress "properties" (Some "structural_deadlock_proofs");
   let answer=ref None in
   Early_proofs.within ~check ~start config (fun check deadline->
     answer:=match Deadlock_proof.drain_tokens ~check net with
       | Some(firings,markings)->
         let kind="single_input_deadlock_witness" in
         Some(deadlock_result ~implementation:kind ~details:[]
           (`Assoc["kind",`String kind]) (deadlock_trace firings markings) true)
       | None->
         let now=Unix.gettimeofday() in
         let until=now+.(deadline-.now)*.0.5 in
         let check_local ()=check();if Unix.gettimeofday()>=until then raise Early_proofs.Budget in
         let proof=try Deadlock_proof.unit_invariant_cover ~check:check_local net with Early_proofs.Budget->None in
         (match proof with
          | Some proof->Some(deadlock_result ~implementation:"unit_invariant_propagation" ~details:[] proof `Null false)
          | None->Option.map(fun (firings,markings)->
            let kind="directed_deadlock_witness" in
            deadlock_result ~implementation:kind ~details:[] (`Assoc["kind",`String kind])
              (deadlock_trace firings markings) true)(Early_proofs.directed_deadlock ~check net)));
   if Option.is_none !answer then Early_proofs.within ~check ~start config (fun check deadline->
     progress "properties" (Some "deadlock_proofs_before_quotient");
     let reduction=Reduction.analyze ~check net config in
     let proof=match Deadlock_proof.prove ~check net reduction with
       | Some _ as proof->proof
       | None->Deadlock_proof.prove_with_constraints ~check
           ~timeout:(min 2. (max 0. (deadline-.Unix.gettimeofday()))) net reduction in
     let proof,witness=match proof with
       | Some _->proof,None
       | None->
         let now=Unix.gettimeofday() in
         Deadlock_proof.search_state_equation ~check ~deadline:(now+.(deadline-.now)*.0.75) net reduction in
     answer:=match proof,witness with
       | Some proof,_->Some(deadlock_result ~implementation:"certified_deadlock_cover" ~details:[]
           (Deadlock_proof.to_json net proof) `Null false)
       | None,equation_witness->
         let kind,witness=match equation_witness with
           | Some _->"state_equation_deadlock_witness",equation_witness
           | None->"concrete_deadlock_witness",
             Explicit.find_deadlock ~workers:config.workers ~check ~samples:1024 ~steps:192 net in
         Option.map(fun (firings,markings)->
           deadlock_result ~implementation:kind ~details:[] (`Assoc["kind",`String kind])
             (deadlock_trace firings markings) true)witness);
   !answer
 end else None in
 match always_enabled,early_deadlock with
 | Some tr,_->
   let proof=`Assoc["kind",`String "always_enabled_transition";"transition",`String tr.id] in
   progress ~details:["proof",proof] "properties" (Some "always_enabled_transition");
   deadlock_result ~implementation:"always_enabled_transition" ~details:[] proof `Null false
 | None,Some result->result
 | None,None->
 let stable_marking_proof=if config.exam="StableMarking" && generic_formula=None
      && config.bounds="certified" && not config.diagnostics then begin
   let transfers="stable_marking_unit_transfers" in
   progress "prepare" (Some transfers);
   match transfer_stable_marking ~check net with
   | Some(answer,proof)->Some(transfers,answer,proof)
   | None when config.auto_strat->
     let local="stable_marking_local_groups" in
     progress "properties" (Some local);
     let proof=ref None in
     Early_proofs.within ~check ~start config (fun check _->
       proof:=Stable_marking.prove ~check net);
     (match !proof with
     | Some (proof:Stable_marking.proof)->Some (
       local,false,`Assoc["kind",`String local;
         "startup",`List(List.map(fun id->`String id)proof.startup);
         "active_groups",`Int proof.groups;"pairs_explored",`Int proof.pairs;
         "triples_explored",`Int proof.triples;"local_markings_visited",`Int proof.visited;
         "changed_places",`Int(Array.length net.places)])
     | None->
       let evidence=ref None in
       Early_proofs.within ~check ~start config (fun check deadline->
         evidence:=Early_proofs.stable_changes ~check ~deadline net config);
       Option.map(fun witnesses->
         let kind="stable_marking_firing_witnesses" in
         kind,false,`Assoc["kind",`String kind;"witnesses",`List witnesses])!evidence)
   | None->None
 end else None in
 let grid_group=if config.auto_strat && config.bounds="certified" && not config.diagnostics
    && generic_formula=None && Array.length net.places>=256
    && (config.exam="ReachabilityDeadlock" ||
        (config.exam="StateSpace" && config.strategy<>"explicit" && config.multispace<>"force")) then begin
   progress "prepare" (Some "coordinate_symmetry");
   let exception Detection_budget in
   let deadline=Unix.gettimeofday()+.12. in
   let check_detection ()=check();if Unix.gettimeofday()>=deadline then raise Detection_budget in
   try match Grid_symmetry.detect ~check:check_detection ~prefer_axes:(config.exam="StateSpace") net with
   | None when config.exam="StateSpace"->Grid_symmetry.coupled_population ~check:check_detection net
   | group->group
   with Detection_budget->None
 end else None in
 let grid_result,grid_details=match grid_group with
   | None->Grid_symmetry.Incomplete,[]
   | Some group->
     let metrics=Grid_symmetry.metrics () in
     let start_probe=Unix.gettimeofday() in
     progress "solve" (Some "coordinate_orbits");
     let result=Grid_symmetry.explore ~check ~deadline:(start_probe+.10.) ~limit:4096
       ~stop_at_deadlock:(config.exam="ReachabilityDeadlock") metrics group net in
     result,["coordinate_orbits",`Assoc[
       "generators",`Int(List.length group.generators);"group_order",`Int(List.length group.permutations);
       "orbits_discovered",`Int metrics.states;"orbits_examined",`Int metrics.examined;
       "initial_enabled",`Int metrics.initial_enabled;"initial_successor_orbits",`Int metrics.initial_orbits;
       "seconds",`Float(Unix.gettimeofday()-.start_probe);
       "complete",`Bool(match result with Grid_symmetry.Complete _->true | _->false)]] in
 let grid_answer=match grid_result with
   | Grid_symmetry.Incomplete->None
   | Grid_symmetry.Deadlock(path,markings)->
     Some(["deadlock",`Bool true],["states",`Null;"deadlocks",`Null],deadlock_trace path markings,false)
   | Grid_symmetry.Complete counts->
     let text value=`String(Z.to_string value) in
     let metrics=["states",text counts.markings;"deadlocks",text counts.deadlocks] in
     if config.exam="ReachabilityDeadlock" then
       Some(["deadlock",`Bool(Z.sign counts.deadlocks>0)],metrics,`Null,true)
     else
       Some([],metrics @ ["transitions",text counts.firings;
         "max_token_per_marking",text counts.maximum_sum;
         "max_token_in_place",text counts.maximum_place],`Null,true) in
 match stable_marking_proof,grid_answer with
 | Some witness,_->
   stable_marking_proof_result ~start ~parsed ~progress witness
 | None,Some(verdicts,metrics,trace,complete)->
   List.iter Progress.verdict verdicts;
   if config.exam="StateSpace" then
     List.iter(fun (key,value)->Progress.exact_metric key value)metrics;
   `Assoc(grid_details @ metrics @ [
     "implementation",`String "coordinate_orbits";
     "variables",`Null;"nodes",`Null;
     "verdicts",`Assoc verdicts;"trace",trace;"reachability_complete",`Bool complete;
     "timings",`Assoc["parse",`Float(parsed-.start);
       "solve",`Float(Unix.gettimeofday()-.parsed)]])
 | None,None->
 let marking_only=config.requests_ast && config.exam="ReachabilityCardinality" &&
   Option.fold ~none:false ~some:(fun path->
     List.for_all(fun (p:Property.t)->match p.formula with
       | Property.EF predicate | Property.AG predicate -> Property.cardinality_predicate predicate
       | _ -> false)(Property.load path))properties in
 let request_plan = if not config.requests_ast then None else begin
   let dag=Request_ast.create() in
   let submitted=ref 0 in
   let add request=incr submitted;Request_ast.add dag (Request_optimizer.simplify request) in
   let roots=ref [] in
   (match config.exam with
    | "StateSpace" ->
      let states=add(Request_ast.State_count 0)
      and transitions=add(Request_ast.Transition_count 0)
      and max_tokens=add(Request_ast.Maximum(0,Request_ast.Tokens
        (Array.to_list(Array.map(fun (place:Petri.place)->place.id) net.places))))
      in
      let places=Array.to_list(Array.map(fun (place:Petri.place)->
        add(Request_ast.Maximum(0,Request_ast.Tokens [place.id])))net.places) in
      roots:=[states;transitions;max_tokens]@places
    | "ReachabilityDeadlock" when component_deadlock->
      roots:=[add(Request_ast.EF(0,Property.Deadlock))]
    | "UpperBounds" -> Option.iter(fun properties->
        Property.bounds properties |> List.iter(fun (_id,places)->
          ignore(add(Request_ast.Maximum(0,Request_ast.Tokens places))))) properties
    | "LTLCardinality" | "LTLFireability" ->
      Option.iter(fun properties->ignore(add(Request_ast.LTL(0,properties)))) properties
    | _ -> Option.iter(fun properties->
        Property.load properties |> List.iter(fun (property:Property.t)->
          let request=match property.formula with
            | Property.EF target->Request_ast.EF(0,target)
            | Property.AG condition->Request_ast.AG(0,condition)
            | formula->Request_ast.CTL(0,formula) in
          ignore(add request))) properties);
   let component_net=if marking_only then
       {net with transitions=Array.of_list(Array.to_list net.transitions |>
         List.filter(fun (tr:Petri.transition)->tr.delta<>[]))}
     else net in
   let decomposition=if component_deadlock || List.mem config.exam ["StateSpace";"UpperBounds";
      "ReachabilityCardinality";"ReachabilityFireability";"CTLCardinality";"CTLFireability"]
     then begin
       let original=Problem_graph.decompose ~check component_net in
       if config.reduction="structural" && not config.diagnostics
           && (config.auto_strat || config.strategy<>"explicit")
           && (config.exam<>"StateSpace" || (config.strategy<>"explicit" && config.multispace<>"force")) then
         let more_than=Option.fold ~none:1 ~some:(fun product->Array.length product.Problem_graph.children)
           original in
         if more_than>=Array.length net.places then original else begin
           progress "prepare" (Some "component_reduction");
           match Problem_graph.decompose_after_reduction ~more_than ~workers:config.workers
               ~constant_guards:(config.exam="StateSpace") ~check component_net with
           | Some _ as refined -> refined
           | None -> original
           | exception Out_of_memory -> Gc.full_major();original
         end
       else original
     end
     else None in
   Option.iter(fun (product:Problem_graph.decomposition)->
     let problem component=component.Problem_graph.id+1 in
     (match config.exam with
      | "StateSpace" ->
        let state_parts=Array.to_list(Array.map(fun component->Request_ast.State_count(problem component))product.children) in
        let state_product=add(Request_ast.Product state_parts) in
        roots:=state_product::!roots
      | "ReachabilityDeadlock"->
        let local=Array.to_list(Array.map(fun component->
          Request_ast.EF(problem component,Property.Deadlock))product.children) in
        roots:=add(Request_ast.All local)::!roots
      | "UpperBounds"->Option.iter(fun properties->
          Property.bounds properties |> List.iter(fun (id,places)->
            let parts=Array.to_list(Array.map(fun component->
              let local=List.filter(fun place->Array.exists(fun (p:Petri.place)->p.id=place)component.Problem_graph.net.places)places in
              if local=[] then None else Some(Request_ast.Maximum(problem component,Request_ast.Tokens local)))product.children)
              |>List.filter_map Fun.id in
            ignore id;
            roots:=add(Request_ast.Sum parts)::!roots))properties
      | "ReachabilityCardinality"|"ReachabilityFireability"|"CTLCardinality"|"CTLFireability" ->
        let rewrite=component_predicate product in
        Option.iter(fun properties->Property.load properties |> List.iter(fun (property:Property.t)->
          let local_query exists formula=match formula with
            | Property.True -> Some(Request_ast.Constant_bool_request true)
            | Property.False -> Some(Request_ast.Constant_bool_request false)
            | _ ->
              Option.map(fun component->
                if exists then Request_ast.EF(problem product.children.(component),formula)
                else Request_ast.AG(problem product.children.(component),formula))
                (request_predicate_component product formula) in
          let children op formulas exists=
            let requests=List.map(local_query exists)formulas in
            if List.for_all Option.is_some requests then
              Some(if op="all" then Request_ast.All(List.filter_map Fun.id requests)
                   else Request_ast.Any(List.filter_map Fun.id requests)) else None in
          let request=match property.formula with
            | Property.EF target -> (match rewrite target with
              | Property.And formulas->children "all" formulas true
              | Property.Or formulas->children "any" formulas true
              | formula->local_query true formula)
            | Property.AG target -> (match rewrite target with
              | Property.And formulas->children "all" formulas false
              | formula->local_query false formula)
            | _->None in
          Option.iter(fun request->let id=add request in roots:=id::!roots)request))properties
      | _->()) ) decomposition;
   let scheduled=Request_scheduler.order dag in
   let components=match decomposition with
     | None->1
     | Some product->Array.length product.children in
   let execution=match config.exam,decomposition with
     | "StateSpace",Some _->"attempt_exact_component_counts_then_global_fallback"
     | "UpperBounds",Some _->"attempt_component_maxima_then_global_fallback"
     | "ReachabilityDeadlock",Some _->"attempt_component_deadlock_then_global_fallback"
     | ("ReachabilityCardinality"|"ReachabilityFireability"|"CTLCardinality"|"CTLFireability"),Some _->"attempt_local_EF_AG_then_global_fallback"
     | _->"existing_global_solver" in
   let discarded=Option.fold ~none:[] ~some:(fun product->product.Problem_graph.disabled_transitions)
     decomposition in
   let summary=`Assoc[
     "enabled",`Bool true;
     "nodes",`Int(Request_ast.size dag);
     "scheduled_nodes",`Int(List.length scheduled);
     "shared_requests",`Int(max 0 (!submitted-Request_ast.size dag));
     "roots",`List(List.map(fun id->`Int id)(List.rev !roots));
     "components",`Int components;
     "decomposed",`Bool(Option.is_some decomposition);
     "certified_dead_transitions",`Int(List.length discarded);
     "global_stutter",`Bool(Option.fold ~none:false ~some:(fun product->product.Problem_graph.certificate.Problem_graph.has_global_stutter) decomposition);
     "execution",`String execution] in
   Some(summary,decomposition)
 end in
 match if generic_formula=None && initial_onesafe_eligible config then pt_initial_unsafe_place ~check net else None with
 | Some witness->initial_unsafe_result ~start ~parsed ~check ~progress config witness
 | None->
 let run_component filename properties config =
   Progress.without_answers(fun()->run_pt_with_fallback ~start ?properties filename config) in
 let local=match request_plan with
   | Some(_,Some product) when List.mem config.exam
       ["ReachabilityCardinality";"ReachabilityFireability";"CTLCardinality";"CTLFireability"]
       && not config.diagnostics ->
     Option.bind properties (solve_independent_reachability ~start ~check ~run_component ~marking_only config product)
   | _->None in
 let solve_remaining properties =
 let bound_history=ref [] in
 let state_space_proofs=Hashtbl.create 2 in
 List.iter(fun (key,value)->Hashtbl.replace state_space_proofs key value)state_space_metrics;
 let state_space_probe_done=ref (Hashtbl.mem state_space_proofs "max_token_in_place" &&
   Hashtbl.mem state_space_proofs "max_token_per_marking") in
 let state_space_witnesses=ref state_space_evidence in
 let working_bounds=ref certified_bounds and working_sum_cap=ref sum_cap in
 let strategy_history=ref [] in
 let coverability_result=ref None in
 let growing_cycle_certified=ref false in
 let coverability_verdicts=Hashtbl.create 16 in
 let multispace_report=ref None in
 let verified_fireability=Hashtbl.create 16 in
 let history_json ()=`List(List.rev !bound_history) in
 let strategy_history_json ()=`List(List.rev !strategy_history) in
 let persist=Progress.write in
 let persist_history ()=persist "bound-history.json" (history_json()) in
 let bound_local_families=ref [] in
 let bound_orbits=lazy(
   if config.auto_strat then begin
     let deadline=Unix.gettimeofday()+.min 5. (config.timeout*.0.02) in
     Some(Grid_symmetry.certified_place_orbits ~check ~deadline ?group:grid_group
       ~local_families:!bound_local_families net)
   end else None) in
 let expand_bounds (config:Config.t) floors (witness:Bound.witness) =
   if config.bounds<>"certified" then fail Bound_exceeded "enabled firing leaves the encoded domain";
   if config.encoding="nupn" && config.strategy<>"explicit" then
     fail Unsupported "NUPN encoding cannot adapt token bounds";
   let orbit place=match Lazy.force bound_orbits with None->[place] | Some members->members.(place) in
   let next,propagated=Bound.expand_floors ~check ~orbit floors witness.violations in
   let expanded=List.map(fun (violation:Bound.violation)->
     `Assoc["place",`String net.places.(violation.place).id;
       "previous",`String(Z.to_string violation.previous);
       "witness",`String(Z.to_string violation.required);
       "raised_to",`String(Z.to_string next.(violation.place))])witness.violations in
   let expanded=expanded @ List.map(fun (place,source)->
     `Assoc["place",`String net.places.(place).id;
       "previous_floor",`String(Z.to_string floors.(place));
       "symmetry_source",`String net.places.(source).id;
       "raised_to",`String(Z.to_string next.(place))])propagated in
   let record=`Assoc["round",`Int(List.length !bound_history+1);
     "transition",`String witness.transition;
     "outcome",`String "overflow_retry";
     "elapsed_seconds",`Float(max 0.(Unix.gettimeofday()-.start));
     "variables",(match witness.variables with None->`Null|Some n->`Int n);
     "expanded",`List expanded] in
   bound_history:=record::!bound_history;persist_history();
   next in
 let with_history result=match result with
  | `Assoc fields->
    let automatic=if config.auto_strat then ["auto_strategy_history",strategy_history_json()] else [] in
    let request_plan=match request_plan with
      | None->[]
      | Some(`Assoc summary,_) when
          List.mem (List.assoc_opt "implementation" fields)
            [Some(`String "multispace");Some(`String "interface_mdd")]->
        ["request_plan",`Assoc(("execution",List.assoc "implementation" fields)::List.remove_assoc "execution" summary)]
      | Some(summary,_)->["request_plan",summary] in
    let multispace=match !multispace_report with None->[] | Some info->["multispace",info] in
    `Assoc(fields @ ["bound_history",history_json()] @ automatic @ request_plan @ multispace @ grid_details)
  | _->result in
 let coverability ()=match !coverability_result with
  | Some result->result
  | None->let result=Coverability.analyze ~check net in coverability_result:=Some result;result in
 let coverability_json result=
   let unbounded=Array.to_list(Array.mapi(fun i maximum->
     match maximum with None->Some(`String net.places.(i).id)|Some _->None)result.Coverability.maxima)
     |>List.filter_map Fun.id in
   `Assoc["nodes",`Int result.expanded;"unbounded_places",`List unbounded] in
 let answer_unbounded_state_space result=
   let started=Unix.gettimeofday() in
   with_history(`Assoc["implementation",`String "coverability_tree";
     "states",`Null;"transitions",`Null;"max_token_per_marking",`Null;"max_token_in_place",`Null;
     "state_space_finite",`Bool false;"coverability",coverability_json result;
     "verdicts",`Assoc[];"reachability_complete",`Bool true;"trace",`Null;"nodes",`Null;
     "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(started-.parsed);
       "solve",`Float(Unix.gettimeofday()-.started);"count_exact",`Float 0.]]) in
 let answer_coverable_exam result =
   let started=Unix.gettimeofday() in
   let verdicts=match config.exam with
    | "OneSafe" ->
      let safe=Array.for_all(function Some value->Z.leq value Z.one|None->false)result.Coverability.maxima in
      ["OneSafe",`Bool safe]
    | "QuasiLiveness" ->
      let live=Array.for_all Fun.id result.Coverability.fireable in
      ["QuasiLiveness",`Bool live]
    | _->[] in
   List.iter Progress.verdict verdicts;
   with_history(`Assoc["implementation",`String "coverability_tree";
     "states",`Null;"verdicts",`Assoc verdicts;"coverability",coverability_json result;
     "reachability_complete",`Bool true;"trace",`Null;"nodes",`Null;
     "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(started-.parsed);
       "solve",`Float(Unix.gettimeofday()-.started);"count_exact",`Float 0.]]) in
 let answer_coverable_bounds result =
   let started=Unix.gettimeofday() in
   let queries=Option.fold ~none:[] ~some:Property.bounds properties in
   let finite=ref [] and unbounded=ref [] in
   List.iter(fun (id,places)->
     let indices=List.map(Petri.place_index net)places in
     match Coverability.maximum_sum result indices with
     | Some value->let value=`String(Z.to_string value) in finite:=(id,value)::!finite;Progress.verdict(id,value)
     | None->unbounded:=id::!unbounded)queries;
   with_history(`Assoc["implementation",`String "coverability_tree";
     "states",`Null;"verdicts",`Assoc(List.rev !finite);
     "unbounded_bounds",`List(List.rev_map(fun id->`String id)!unbounded);
     "coverability",coverability_json result;"reachability_complete",`Bool true;
     "trace",`Null;"nodes",`Null;
     "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(started-.parsed);
       "solve",`Float(Unix.gettimeofday()-.started);"count_exact",`Float 0.]]) in
 let answer_coverable_reachability result =
   let supported=ref [] and unresolved=ref [] in
   let enabled marking (transition:Petri.transition) =
     List.for_all(fun(place,needed)->match marking.(place) with
       | None->true|Some value->Z.geq value needed)transition.pre in
   let rec predicate marking = function
     | Property.True->Some true
     | Property.False->Some false
     | Property.Fireable ids->Some(List.exists(fun id->enabled marking (Petri.transition net id))ids)
     | Property.Le(Property.Constant threshold,Property.Tokens places)->
       if Z.sign threshold<=0 then Some true else
       let sum=List.fold_left(fun total id->match marking.(Petri.place_index net id) with
         | None->threshold
         | Some value->Z.add total value)Z.zero places in
       Some(Z.geq sum threshold)
     | Property.And formulas->
       let values=List.map(predicate marking)formulas in
       if List.for_all Option.is_some values then Some(List.for_all Option.get values) else None
     | Property.Or formulas->
       let values=List.map(predicate marking)formulas in
       if List.for_all Option.is_some values then Some(List.exists Option.get values) else None
     | _->None in
   Option.iter(fun path->
     Property.load path |> List.iter(fun (property:Property.t)->
       match Early_proofs.target property.formula with
       | Some(target,answer,false)
         when List.for_all(fun marking->Option.is_some(predicate marking target))result.Coverability.markings ->
         let value=List.exists(fun marking->predicate marking target=Some true)result.markings in
         supported:=(property.id,`Bool (if value then answer else not answer))::!supported
       | _->unresolved:=property.id::!unresolved))properties;
   List.iter(fun (id,value)->
     Hashtbl.replace coverability_verdicts id value;
     Progress.verdict(id,value)) !supported;
   if !unresolved=[] && !supported<>[] then begin
     let started=Unix.gettimeofday() in
     Some(with_history(`Assoc["implementation",`String "coverability_tree";"states",`Null;
       "verdicts",`Assoc(List.rev !supported);"coverability",coverability_json result;
       "reachability_complete",`Bool true;"trace",`Null;"nodes",`Null;
       "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(started-.parsed);
         "solve",`Float(Unix.gettimeofday()-.started);"count_exact",`Float 0.]]))
   end else None in
 let coverability_action floors =
   if List.length !bound_history<2 ||
      not(List.mem config.exam ["StateSpace";"UpperBounds";"OneSafe";"QuasiLiveness";
        "ReachabilityCardinality";"ReachabilityFireability"])
   then None
   else
     let result=coverability() in
     match config.exam with
     | "StateSpace" when Array.exists Option.is_none result.Coverability.maxima ->
       Some(`Result(answer_unbounded_state_space result))
     | "StateSpace" ->
       let exact=Array.map Option.get result.Coverability.maxima in
       Some(`Retry(Array.mapi(fun i value->Z.max value floors.(i))exact))
     | "UpperBounds"->Some(`Result(answer_coverable_bounds result))
     | "OneSafe"|"QuasiLiveness"->Some(`Result(answer_coverable_exam result))
     | "ReachabilityCardinality"|"ReachabilityFireability"->
       Option.map(fun answer->`Result answer)(answer_coverable_reachability result)
     | _->None in
 let report_multispace info =
   multispace_report:=Some info;
   Progress.write "multispace.json" info in
 let multispace_fallback reason =
   if config.exam="StateSpace" && config.multispace<>"off" then
     report_multispace (`Assoc["enabled",`Bool false;"reason",`String reason]) in
 let independent_result=match request_plan,local with
  | _,Some {remaining=[];verdicts;component_count;profiles;_}->
    Some(`Assoc["implementation",`String "independent_components";
      "states",`Null;"deadlocks",`Null;"verdicts",`Assoc verdicts;"reachability_complete",`Bool false;
      "variables",`Int 0;"nodes",`Null;"components",`Int component_count;
      "counting",`Null;"native_stats",`Null;"native_peak_bytes",`Null;"component_profiles",`List profiles])
  | Some(_,Some product),_ when component_deadlock ->
    solve_independent_deadlock ~check ~run_component config net product
  | Some(_,Some product),_ when config.exam="StateSpace" && not config.diagnostics
      && config.strategy<>"explicit" && config.multispace<>"force" ->
    solve_independent_state_space ~check ~run_component config product
  | Some(_,Some product),_ when config.exam="UpperBounds" && not config.diagnostics ->
    Option.bind properties (solve_independent_upper_bounds ~check ~run_component config product)
  | _->None in
 match independent_result with
 | Some result->multispace_fallback "independent_components_selected";with_history result
 | None->
 if config.strategy="explicit" && not config.auto_strat then begin
   multispace_fallback "explicit_strategy_selected";
   if config.exam<>"StateSpace" && config.exam<>"ReachabilityDeadlock" then fail Unsupported "explicit strategy supports StateSpace and ReachabilityDeadlock";
   let rec attempt floors =
    check();
    let reduction=if config.bounds="certified" then Some(Reduction.analyze ~check ?floor_bounds:floors net config) else None in
    progress "solve" None;
    try
     let graph=Explicit.explore ~check ?bounds:(Option.map(fun r->(Reduction.bounds r))reduction)
       ?certified_bounds:(Option.map(fun r->(Reduction.certified r))reduction)
       ?on_bound_exceeded:(if config.bounds="certified" then Some(fun witness->raise(Bound.Overflow witness)) else None)
       ~bound:config.bound net in
     let deadlocked=config.exam="ReachabilityDeadlock" && Array.exists(fun e->e=[])graph.edges in
     let trace=if config.exam="ReachabilityDeadlock" then
       let index=ref None in Array.iteri(fun i es->if es=[] && !index=None then index:=Some i)graph.edges;
       match !index with None->`Null | Some i->`Assoc["transitions",`List(List.map(fun id->`String id)(Explicit.trace graph i))]
       else `Null in
     let finished=Unix.gettimeofday() in
     let state_space_fields=if config.exam="StateSpace" then begin
       let transitions=Array.fold_left(fun total edges->Z.add total(Z.of_int(List.length edges)))Z.zero graph.edges in
       let max_per_marking=Array.fold_left(fun maximum marking->
         max maximum (Array.fold_left Z.add Z.zero marking))Z.zero graph.states in
       let max_in_place=Array.fold_left(fun maximum marking->
         Array.fold_left Z.max maximum marking)Z.zero graph.states in
       ["transitions",`String(Z.to_string transitions);
        "max_token_per_marking",`String(Z.to_string max_per_marking);
        "max_token_in_place",`String(Z.to_string max_in_place)]
     end else [] in
     let states=if config.exam="StateSpace" then `String(string_of_int(Array.length graph.states)) else `Null in
     List.iter(fun (key,value)->Progress.exact_metric key value)(
       if config.exam="StateSpace" then ("states",states)::state_space_fields else []);
     `Assoc(["trace",trace;"states",states;"deadlocks",`Null] @ state_space_fields @
       ["verdicts",`Assoc(if config.exam="ReachabilityDeadlock" then ["deadlock",`Bool deadlocked] else []);
       "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float 0.;"solve",`Float(finished-.parsed);"properties",`Float 0.;"count_exact",`Float 0.]] )
    with Bound.Overflow witness->
     let floors=Option.value ~default:(initial_floors net config) floors in
     (match coverability_action floors with
      | Some(`Result result)->result
      | Some(`Retry next)->Gc.full_major();attempt(Some next)
      | None->let next=expand_bounds config floors witness in Gc.full_major();attempt(Some next))
   in
   (try with_history(attempt None) with
    | Status.Error(status,message) when !bound_history<>[] ->persist_history();raise(Adaptive_error(status,message,history_json()))
    | Out_of_memory when !bound_history<>[] ->persist_history();raise(Adaptive_error(Out_of_memory,"out of memory after adaptive bound expansion",history_json())))
 end else begin
   let stable_witnesses=lazy(
     if config.exam="StableMarking" && not config.diagnostics && config.bounds="certified" then
       Option.bind (Property.stable_marking_groups ~check net generic_formula)
         (Explicit.stable_marking_witnesses ~check net)
     else None) in
   let profile_events=if Sys.getenv_opt "MCC_PROFILE_EVENTS"=Some "1" then
     let checkpoint=Progress.create ~filename:"event-profile.json" ~started:start () in
     Some(fun step details->checkpoint ~details "prepare" (Some step))
     else None in
   (* Keep the Table manager and the reachable root alive across adaptive
      retries. Other roots, images and caches remain local to each attempt. *)
   let module Retry_table=Robdds.Table.Make(Symbolic.V) in
   let table_checkpoint=ref None in
   let previous_reservation=ref None in
   let solve (config:Config.t) ~selection ~population ?multispace ?monotone
       ~(progress : ?details:(string * Yojson.Safe.t) list -> string -> string option -> unit) backend plan =
   let net=Option.fold ~none:net ~some:(fun p->p.Population.net)population in
   let proof_start=Unix.gettimeofday() in
   let bound_queries=lazy(match properties with
     | None->fail Invalid_input "--properties is required"
     | Some path->Property.bounds path) in
   let publish_bound id n=Progress.verdict (id,`String(Z.to_string n)) in
   let excluded_thresholds=ref [] in
   let exclude_threshold id threshold =
     let threshold=match List.assoc_opt id !excluded_thresholds with
       | None->threshold | Some previous->Z.min previous threshold in
     excluded_thresholds:=(id,threshold)::List.remove_assoc id !excluded_thresholds in
   let bound_values values=`Assoc(List.map(fun (id,n)->id,`String(Z.to_string n))values) in
   let bound_witnesses=match plan with
     | Symbolic.Reduced(reduction,_,_) when config.exam="UpperBounds"
          && Option.is_none population && not config.diagnostics && config.bounds="certified" ->
       progress "properties" (Some "upper_bound_witnesses");
       let queries=Lazy.force bound_queries in
       let ids=List.map fst queries in
       if List.length (List.sort_uniq String.compare ids)<>List.length ids then [] else
       let timeout=max 0. (config.timeout-.(Unix.gettimeofday()-.start)) in
       let certified=ref [] in
       let report proved=
         progress ~details:["upper_bounds",`Assoc[
           "queries",`Int(List.length queries);
           "certified_bounds",bound_values !certified;
           "unreachable_thresholds",bound_values !excluded_thresholds;
           "proved_queries",`Int proved]]
           "properties" (Some "upper_bound_witnesses") in
       let witnesses=Explicit.upper_bound_witnesses ~workers:config.workers ~timeout ~check ~on_result:publish_bound
         ~state_equation:early_enabled
         ~on_certified:(fun bounds->certified:=bounds;report 0)
         ~on_excluded:exclude_threshold net reduction queries in
       report (List.length witnesses);
       witnesses
     | _->[] in
   if config.exam="StableMarking" && not config.diagnostics && config.bounds="certified" then
     progress "properties" (Some "stable_marking_witnesses");
   let deadlock_proof,equation_witness=match plan with
     | Symbolic.Reduced(reduction,_,_) when config.exam="ReachabilityDeadlock"
          && (not early_enabled || Option.is_some generic_formula)
          && Option.is_none population && not config.diagnostics && config.bounds="certified" ->
       progress "properties" (Some "certified_deadlock_cover");
       (match Deadlock_proof.prove ~check net reduction with
        | None when early_enabled->
          (match Deadlock_proof.prove_with_constraints ~check ~timeout:2. net reduction with
           | Some proof->Some proof,None
           | None when generic_formula=None->
             let now=Unix.gettimeofday() in
             let deadline=now+.min 30. (max 0. (start+.config.timeout-.now)*.0.05) in
             progress "properties" (Some "deadlock_state_equation");
             Deadlock_proof.search_state_equation ~check ~deadline net reduction
           | None->None,None)
        | answer->answer,None)
     | _ -> None,None in
   let concrete_deadlock=match equation_witness with
   | Some _ as witness->witness
   | None when config.exam="ReachabilityDeadlock" && backend=Config.Table
        && Option.is_none deadlock_proof && Option.is_none population && Option.is_none generic_formula
        && not config.diagnostics && config.bounds="certified" ->
     progress "properties" (Some "concrete_deadlock_probe");
     let exception Probe_budget in
     let deadline=Unix.gettimeofday()+.5. in
     let check_probe ()=check();if Unix.gettimeofday()>=deadline then raise Probe_budget in
     (try Explicit.find_deadlock ~workers:config.workers ~check:check_probe ~samples:1024 ~steps:192 net
     with Probe_budget->None)
   | None->None in
   let direct_safety=match plan with
     | Symbolic.Reduced(reduction,_,_) when List.mem config.exam ["OneSafe";"QuasiLiveness"]
         && generic_formula=None && Option.is_none population && not config.diagnostics
         && config.bounds="certified" &&
           (config.exam<>"OneSafe" || not(Reduction.one_safe reduction)) ->
       progress "properties" (Some "backward_coverability");
       let timeout=min 120. (max 0. (config.timeout-.(Unix.gettimeofday()-.start))) in
       Explicit.direct_safety_or_quasi ~workers:config.workers ~timeout ~check net reduction ~one_safe:(config.exam="OneSafe")
     | _->None in
   match direct_safety,concrete_deadlock with
   | Some(answer,detail),_ ->
     let verdict=config.exam,`Bool answer in
     Progress.verdict verdict;
     let proof=match detail with
       | None->[]
       | Some(id,path)->["target",`String id;"firings",`List(List.map(fun id->`String id)path)] in
     with_history (`Assoc(selection @ [
       "implementation",`String "backward_coverability";"states",`Null;"deadlocks",`Null;"nodes",`Null;
       "variables",`Int(Z.to_int(Symbolic.required_variables plan));"reachability_complete",`Bool false;
       "verdicts",`Assoc[verdict];"proof",`Assoc(("kind",`String "backward_coverability")::proof);
       "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(proof_start-.parsed);
         "solve",`Float 0.;"properties",`Float(Unix.gettimeofday()-.proof_start)]]))
   | None,Some(transitions,markings)->
     Progress.verdict ("deadlock",`Bool true);
     with_history (`Assoc(selection @ [
       "implementation",`String "explicit_witness";"states",`Null;"deadlocks",`Null;"nodes",`Null;
       "verdicts",`Assoc["deadlock",`Bool true];"reachability_complete",`Bool false;
       "proof",`Assoc["kind",`String (if Option.is_some equation_witness
         then "state_equation_deadlock_witness" else "concrete_deadlock_witness")];
       "trace",deadlock_trace transitions markings;
       "variables",`Int(Z.to_int(Symbolic.required_variables plan));
       "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(proof_start-.parsed);
         "solve",`Float 0.;"properties",`Float(Unix.gettimeofday()-.proof_start);"count_exact",`Float 0.]]))
   | None,None->
   match Lazy.force stable_witnesses,deadlock_proof,plan with
   | None,None,Symbolic.Reduced(_,layout,stages)
     when bound_witnesses<>[] && List.length bound_witnesses=List.length(Lazy.force bound_queries) ->
     let certificate=List.rev_map(fun (id,(bound,path))->
       `Assoc["id",`String id;"bound",`String(Z.to_string bound);
         "firings",`List(List.map(fun (id,count)->
           `Assoc["transition",`String id;"count",`String(Z.to_string count)])path)])bound_witnesses in
     let verdicts=List.rev_map(fun (id,(bound,_))->id,`String(Z.to_string bound))bound_witnesses in
     let proof=match !excluded_thresholds with
       | []->["kind",`String "certified_bounds_with_firing_witnesses"]
       | thresholds->["kind",`String "upper_bounds_with_backward_coverability";
         "unreachable_thresholds",bound_values thresholds] in
     let finished=Unix.gettimeofday() in
     with_history (`Assoc(selection @ [
       "implementation",`Null;"states",`Null;"deadlocks",`Null;"nodes",`Null;
       "verdicts",`Assoc verdicts;"reachability_complete",`Bool false;"trace",`Null;
       "proof",`Assoc(proof@["witnesses",`List certificate]);
       "variables",`Int(Z.to_int layout.required);"state_variables",`Int(Z.to_int layout.state);
       "preparation",`Assoc(List.rev_map(fun (name,seconds)->name,`Float seconds)stages);
       "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(proof_start-.parsed);
         "solve",`Float 0.;"properties",`Float(finished-.proof_start);"count_exact",`Float 0.]]))
   | Some witnesses,_,_ ->
     check();
     let certificate=List.mapi(fun group path->
       `Assoc["group",`Int group;"transitions",`List(List.map (fun id->`String id) path)])witnesses in
     with_history (`Assoc(selection @ [
       "implementation",`Null;"states",`Null;"deadlocks",`Null;"nodes",`Null;
       "variables",`Int(Z.to_int(Symbolic.required_variables plan));
       "verdicts",`Assoc["StableMarking",`Bool false];"reachability_complete",`Bool false;
       "proof",`Assoc["kind",`String "stable_marking_witnesses";"witnesses",`List certificate];
       "trace",`Null;
       "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(proof_start-.parsed);
         "solve",`Float 0.;"properties",`Float(Unix.gettimeofday()-.proof_start);"count_exact",`Float 0.]]))
   | None,Some proof,Symbolic.Reduced(_,layout,stages) ->
     let finished=Unix.gettimeofday() in
     check();
     with_history (`Assoc(selection @ [
       "implementation",`Null;"states",`Null;"deadlocks",`String "0";"nodes",`Null;
       "verdicts",`Assoc["deadlock",`Bool false];"reachability_complete",`Bool false;
       "proof",Deadlock_proof.to_json net proof;"trace",`Null;
       "variables",`Int(Z.to_int layout.required);
       "state_variables",`Int(Z.to_int layout.state);
       "preparation",`Assoc(List.rev_map(fun (name,seconds)->name,`Float seconds)stages);
       "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(proof_start-.parsed);
         "solve",`Float 0.;"properties",`Float(finished-.proof_start);"count_exact",`Float 0.]]))
   | None,None,Symbolic.Reduced(reduction,layout,stages)
     when config.exam="OneSafe" && generic_formula=None && Option.is_none population && not config.diagnostics
          && Reduction.one_safe reduction ->
     progress "properties" (Some "certified_place_bounds");
     check();
     let details=Reduction.to_json ~required:layout.required
       ~capacity:(Config.variable_capacity backend) net reduction in
     check();
     let finished=Unix.gettimeofday() in
     with_history (`Assoc(selection @ [
       "implementation",`Null;"states",`Null;"deadlocks",`Null;"nodes",`Null;
       "verdicts",`Assoc["OneSafe",`Bool true];"reachability_complete",`Bool false;
       "proof",`Assoc["kind",`String "certified_place_bounds";
         "places",`Int(Array.length (Reduction.bounds reduction))];
       "trace",`Null;"variables",`Int(Z.to_int layout.required);
       "state_variables",`Int(Z.to_int layout.state);
       "preparation",`Assoc(List.rev_map(fun (name,seconds)->name,`Float seconds)stages);
       "reduction",details;"native_stats",`Null;"native_solve",`Null;"native_peak_bytes",`Null;
       "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(finished-.parsed);
         "solve",`Float 0.;"properties",`Float 0.;"count_exact",`Float 0.]]))
   | _ ->
   (* The direct proofs above need the reduction, but never allocate a ROBDD. *)
   if Option.is_none multispace then
     Config.check_symbolic_variables (Symbolic.required_variables plan);
   let native=backend=Config.C68mt in
   let sample_bdd_progress=ref ignore in
   let packed,table_check,with_budget,table_details=if native then begin
     if config.diagnostics then Unix.putenv "ROBDD_C68MT_METRICS" "1";
     let budget=match Sys.getenv_opt "MCC_C68MT_NATIVE_LIMIT" with
      | Some size->Config.memory_bytes size
      | None->Config.memory_bytes config.memory / 4 * 3 in
     Unix.putenv "ROBDD_C68MT_MEMORY_LIMIT" (string_of_int budget);
     let module Native=Robdds.C68MT.Make(struct let workers=config.workers let segments=64 end)(Symbolic.V) in
     (module struct
       include Native
       let with_operation_check ~check run=check();run ()
       let intersects a b=not(equals f ((&&&) a b))
       let and_exists_assign vars a b assigned=(&&&) assigned (and_exists vars a b)
       let and_exists_assign_except vars a b assigned known=(&&&) (and_exists_assign vars a b assigned) (not' known)
       let and_exists_many vars root sources=Array.map (and_exists vars root) sources
       let restrict_constants fixed root=
         let cube=match fixed with []->t|_->conj(List.map(fun(v,value)->assertvar v value)fixed) in
         and_exists (VarsSet.from_list(List.map fst fixed)) root cube
       let save_reached _ _ _=()
       let restore_reached _=None
       let restore_closed _ _ ~on_root:_=None
       let close_below ~level:_ ~close:_ _=None
     end : Bdd),check,(fun run -> run ()),(fun () -> [])
   end else begin
     let module Table=Retry_table in
     let table_details ()=Progress.table_statistics (Table.statistics ()) (Table.memory_statistics ()) in
     let with_budget run=Progress.with_table_statistics table_details (fun () ->
       Table.with_budget ~on_sample:(fun()-> !sample_bdd_progress ())
         ~memory_used:(Property_schedule.memory_reader ()) ~memory:(Config.memory_bytes config.memory) ~check run) in
     (module struct
       include Table
       let save_reached schema root closed=table_checkpoint:=Some(schema,root,closed)
       let restore_reached schema=
         Option.bind !table_checkpoint (fun (old,root,_)->
           Option.bind (Symbolic.restart_mapping old schema) (fun (mapping,zeros)->
             try Some(rename_with_zeros ~mapping ~zeros root) with Invalid_argument _->None))
       let restore_closed schema groups ~on_root=
         Option.bind !table_checkpoint (fun (old,_,closed)->
           Option.bind (Symbolic.restart_mapping old schema) (fun (mapping,zeros)->
             let matched=Symbolic.match_block_checkpoints groups closed in
             let by_epoch=Hashtbl.create 32 in
             Array.iteri(fun index->
               Option.iter(fun (c:t Symbolic.block_checkpoint)->
                 let indices=match Hashtbl.find_opt by_epoch c.epoch with
                   | None->[] | Some(_,indices)->indices in
                 Hashtbl.replace by_epoch c.epoch (c.root,index::indices)))matched;
             let roots=Hashtbl.to_seq by_epoch |> List.of_seq
               |> List.sort(fun (a,_) (b,_)->Int.compare a b) |> Array.of_list in
             let publish i root=
               let epoch,(_,indices)=roots.(i) in
               List.iter(fun index->on_root index epoch root)indices in
             try
               ignore(rename_with_zeros_many ~on_root:publish ~mapping ~zeros
                 (Array.to_list(Array.map(fun (_, (root,_))->root)roots)));
               Some ()
             with Invalid_argument _->None))
     end : Bdd),Table.checkpoint,with_budget,table_details
   end in
   let (module B : Bdd)=packed in
   let check=table_check in
   let profile_phase=ref ("prepare",None) in
   let progress ?(details=[]) phase step=
     profile_phase:=(phase,step);
     progress ~details:(details @ table_details ()) phase step in
   let prepare_progress step=progress "prepare" (Some step) in
   let run () = match monotone,multispace with
   | Some phases,_ ->
     let module M=Monotone_space.Make(B) in
     let details=Monotone_space.diagnostics phases in
     let prepared=Unix.gettimeofday() in
     let current=ref ("phase_compile",[]) and next_sample=ref 0. in
     let sample ()=
       let step,fields= !current in
       Progress.write "monotone-space.json" (`Assoc(details @ fields @ table_details() @ ["step",`String step]));
       progress ~details:(details @ fields) "solve" (Some step);
       next_sample:=Unix.gettimeofday()+.10. in
     let report step fields=current:=(step,fields);sample () in
     sample_bdd_progress:=(fun()->if Unix.gettimeofday()>= !next_sample then sample ());
     let result=M.solve ~check ~progress:report ~backend
       ~on_states_complete:(fun value->Progress.exact_metric "states" (`String(Z.to_string value)))
       ~known_max_tokens:(Hashtbl.find_opt state_space_proofs "max_token_per_marking")
       ~known_max_place:(Hashtbl.find_opt state_space_proofs "max_token_in_place") plan net config phases in
     let metrics=["states",result.states;"transitions",result.transitions;
       "max_token_per_marking",result.max_tokens;"max_token_in_place",result.max_place] in
     let fields=List.map(fun(key,value)->key,`String(Z.to_string value))metrics in
     List.iter(fun(key,value)->Progress.exact_metric key value)fields;
     let phases_details=details @ ["completed_phases",`Int result.phases;
       "peak_phase_variables",`Int result.peak_bits;"peak_internal_transitions",`Int result.peak_internal] in
     report_multispace (`Assoc(["enabled",`Bool true;"reason",`String "certified_monotone_phases"]@phases_details));
     with_history(`Assoc(selection @ table_details() @ fields @ [
       "implementation",`String "monotone_multispace";"backend",`String(Config.backend_name backend);
       "variables",`Int result.peak_bits;"state_variables",`Int result.peak_bits;
       "verdicts",`Assoc[];"reachability_complete",`Bool true;"trace",`Null;"nodes",`Null;
       "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(prepared-.parsed);
         "solve",`Float(Unix.gettimeofday()-.prepared);"count_exact",`Float 0.]]))
   | None,Some plan->
     let module M=Multispace.Make(B) in
     let layout=Multispace.diagnostics plan in
     let prepared=Unix.gettimeofday() in
     let solution=M.solve ~check ~backend ~progress:(fun step->progress ~details:layout "solve" (Some step)) plan in
     let solved=Unix.gettimeofday() in
     progress ~details:layout "count_exact" (Some "multispace");
     check();
     let states=M.count solution in
     Progress.exact_metric "states" (`String(Z.to_string states));
     let transitions,max_tokens,max_place=M.state_space_metrics ~check solution in
     List.iter(fun (key,value)->Progress.exact_metric key (`String(Z.to_string value)))
       ["transitions",transitions;"max_token_per_marking",max_tokens;"max_token_in_place",max_place];
     let counted=Unix.gettimeofday() in
     let metrics=M.timings solution in
     check();
     report_multispace (`Assoc(["enabled",`Bool true;"reason",`String "certified_two_modes"] @ layout @ metrics));
     with_history (`Assoc(selection @ table_details () @ [
       "implementation",`String "multispace";"backend",`String(Config.backend_name backend);
       "states",`String(Z.to_string states);
       "transitions",`String(Z.to_string transitions);
       "max_token_per_marking",`String(Z.to_string max_tokens);
       "max_token_in_place",`String(Z.to_string max_place);
       "verdicts",`Assoc[];"reachability_complete",`Bool true;"trace",`Null;"nodes",`Null;
       "variables",`Int(Multispace.required_variables plan);
       "state_variables",List.assoc "max_local_bits" layout;
       "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(prepared-.parsed);
         "solve",`Float(solved-.prepared);"properties",`Float 0.;
         "count_exact",`Float(counted-.solved);"diagnostics",`Float(Unix.gettimeofday()-.counted)]]))
   | None,None->
   let module S=Symbolic.Make(B) in
   let module P=Property.Make(B) in
   let module Temporal=Ltl.Make(B) in
   let predicates=match population with
     | Some quotient->Population.map_predicates ~check quotient certified_predicates
     | None->certified_predicates in
   let compile_constraint=Property.marking_constraint ~check net in
   let constraints=List.filter_map compile_constraint predicates in
   let probe_and a b =
     if native then B.and_exists_bounded ~work:32_768 B.VarsSet.empty a b
     else
       let exception Work_limit in
       let ticks=ref 32 in
       let check_work ()=check();decr ticks;if !ticks=0 then raise Work_limit in
       try Some(B.with_operation_check ~check:check_work (fun()->B.(&&&) a b))
       with Work_limit->None in
   let and_exists_assign=if native then None else Some B.and_exists_assign in
   let and_exists_assign_except=if native then None else Some B.and_exists_assign_except in
   let model=S.compile_prepared ~check ~progress:prepare_progress ?profile_events
     ?and_exists_assign ?and_exists_assign_except ~automatic:early_enabled ~constraints ~probe_and
     ~defer_event_relations:(early_enabled && List.mem config.exam
       ["CTLCardinality";"CTLFireability";"LTLCardinality";"LTLFireability";
        "ReachabilityCardinality";"ReachabilityFireability";"UpperBounds"])
     ~backend plan net config in
   let domain_details=S.constraint_diagnostics model in
   let domain_details=if certified_predicates=[] then domain_details else
     domain_details @ ["learned_predicates",`Int(List.length certified_predicates);
       "not_preserved_by_quotient",`Int(List.length certified_predicates-List.length predicates);
       "not_translated",`Int(List.length predicates-List.length constraints)] in
   if domain_details<>[] then begin
     Progress.write "certified-domain.json" (`Assoc domain_details);
     progress ~details:domain_details "prepare" (Some "certified_marking_constraints")
   end;
   check();
   let ltl_on_the_fly =
     List.mem config.exam ["LTLCardinality";"LTLFireability"] &&
     match S.reduction model with
     | Some reduction ->
       Array.for_all2 (||) (Reduction.certified reduction) (Reduction.invariant_bounds reduction)
     | None -> false in
   let native_start=if native then Some(Robdds.C68MT.stats()) else None in
   let prepared=Unix.gettimeofday() in
   let reachability_properties=lazy(match properties with
     | None->fail Invalid_input "--properties is required"
     | Some path->let formulas=Property.load path in
       let formulas=match population with
         | None->formulas
         | Some quotient->(match Population.map_properties quotient formulas with
           | Some mapped->mapped
           | None->fail Internal_error "population quotient does not preserve fireability properties") in
       let validate=Property.validator net in
       List.iter(fun (p:Property.t)->validate p.formula)formulas;
       List.map(fun (p:Property.t)->match Hashtbl.find_opt coverability_verdicts p.id with
         | Some (`Bool answer)->{p with formula=if answer then Property.True else Property.False}
         | _->p)formulas) in
   let fireability_queries=lazy(
     let formulas=Lazy.force reachability_properties in
     let queries=List.filter_map(fun (p:Property.t)->
       Option.map(fun (goal,answer)->goal,(p.id,`Bool answer))
         (Property.fireability_witness p.formula))formulas in
     if List.length queries=List.length formulas then queries else []) in
   let conjunctive_fireability_targets formula =
     let rec collect acc = function
       | Property.And formulas->List.fold_left(fun result formula->
           match result with None->None | Some acc->collect acc formula)(Some acc)formulas
       | Property.EF target when Property.fireability_predicate target->Some(target::acc)
       | Property.True->Some acc
       | _->None in
     match collect [] formula with Some(_::_ as goals)->Some(List.rev goals) | _->None in
   (* On layouts admitted by compression, stop when all verdicts have
      witnesses. Unresolved queries still use the ordinary fixed point. *)
   let witness_search=match S.reduction model with
     | Some reduction when not config.diagnostics && Z.gt (Reduction.before reduction) (Z.of_int 256)
       && Array.for_all Fun.id (Reduction.invariant_bounds reduction) ->
       (match config.exam,generic_formula with
       | "ReachabilityFireability",_ ->
         Some(List.split(Lazy.force fireability_queries))
       | _->None)
     | _->None in
   let quasi_liveness_witnesses=match config.exam,S.reduction model with
     | "QuasiLiveness",Some reduction when not config.diagnostics
         && Z.gt (Reduction.before reduction) (Z.of_int 256)
         && Array.for_all Fun.id (Reduction.invariant_bounds reduction) ->
       (match generic_formula with
        | Some formula->conjunctive_fireability_targets formula
        | None->Some(Array.to_list(Array.map(fun (tr:Petri.transition)->
            Property.Fireable[tr.id])net.transitions)))
     | _->None in
   let exception Witnessed of (string * Yojson.Safe.t) list * Yojson.Safe.t option in
   let on_states=match quasi_liveness_witnesses with
     | Some goals->
       let remaining=ref goals in
       fun states->
         remaining:=List.filter(fun goal->
           check();B.equals B.f (P.evaluate ~check model states goal)) !remaining;
         if !remaining=[] then raise(Witnessed(
           ["QuasiLiveness",`Bool true],Some(`Assoc[
             "kind",`String "verified_quasi_liveness_witnesses";
             "targets",`Int(List.length goals)])))
     | None->match witness_search with
     | Some (goals,verdicts) when goals<>[] && config.exam="ReachabilityFireability" ->
       let remaining=ref(List.combine goals verdicts) in
       fun states->
         remaining:=List.filter(fun (goal,answer)->
           check();
           if B.equals B.f (P.evaluate ~check model states goal) then true
           else begin Progress.verdict answer;false end
         ) !remaining;
         if !remaining=[] then raise(Witnessed(verdicts,None))
     | Some (goals,verdicts) when goals<>[] ->
       let remaining=ref goals in
       fun states->
         remaining:=List.filter(fun goal->check();B.equals B.f (P.evaluate ~check model states goal)) !remaining;
         if !remaining=[] then raise(Witnessed(verdicts,None))
     | _->fun _->() in
   let sample_fireability=match S.reduction model with
     | Some reduction when config.exam="ReachabilityFireability" && not config.diagnostics
         && config.bounds="certified"
         && List.mem config.strategy ["bfs-frontier";"bfs-reached";"chaining"]
         && Array.exists not (Reduction.invariant_bounds reduction) ->
       (match Lazy.force fireability_queries with
       | []->None
       | queries->
         let previous_round=ref 0 and next_sample=ref 0. in
         let rec holds marking = function
           | Property.Neg goal->not(holds marking goal)
           | Property.And goals->List.for_all (holds marking) goals
           | Property.Or goals->List.exists (holds marking) goals
           | atom->Property.atom net marking atom in
         Some(fun reached->
           let now=Unix.gettimeofday() and round=S.rounds model in
           if now>= !next_sample || (round<=4 && round<> !previous_round) then begin
             previous_round:=round;
             List.iter(fun (goal,answer)->
               if not(Hashtbl.mem verified_fireability goal) then begin
                 check();
                 let target=P.evaluate ~check model reached goal in
                 match S.witness ~check ~allow_incomplete:true model ~reached ~target with
                 | None->()
                 | Some(transitions,markings)->
                   if not(holds (List.hd(List.rev markings)) goal) then
                     fail Internal_error "fireability witness does not satisfy its goal";
                   Hashtbl.add verified_fireability goal transitions
               end;
               if Hashtbl.mem verified_fireability goal then Progress.verdict answer
             )queries;
             next_sample:=Unix.gettimeofday()+.5.;
             if List.for_all(fun (goal,_)->Hashtbl.mem verified_fireability goal)queries then begin
               let witnesses=List.map(fun (goal,(id,verdict))->
                 let transitions=Hashtbl.find verified_fireability goal in
                 `Assoc["id",`String id;"verdict",verdict;
                   "transitions",`List(List.map(fun id->`String id)transitions)])queries in
               let proof=`Assoc["kind",`String "verified_fireability_witnesses";"witnesses",`List witnesses] in
               raise(Witnessed(List.map snd queries,Some proof))
             end
           end))
     | _->None in
   let on_states=match sample_fireability with
     | Some sample when config.strategy="chaining"->sample
     | _->on_states in
   let on_states=
     if not early_enabled || config.exam<>"StableMarking" || Option.is_some generic_formula ||
        Option.is_some population then on_states else
     let candidates=Array.to_list(Array.mapi(fun i (p:Petri.place)->i,p)net.places) in
     let queue=Queue.create () in
     List.iter(fun candidate->Queue.add candidate queue)candidates;
     let changed=ref 0 and last_round=ref (-1) and next_probe=ref 0. in
     fun states->
       on_states states;
       let now=Unix.gettimeofday() and round=S.rounds model in
       if round<> !last_round && now>= !next_probe && not(B.equals B.f states) then begin
         last_round:=round;
         for _=1 to min 64 (Queue.length queue) do
           check();
           let i,(place:Petri.place)=Queue.take queue in
           let initial_value=S.token_value model i place.initial in
           (* These sets contain only reached markings. Finding one outside
              the initial value proves variation even before saturation. *)
           match probe_and states (B.not' initial_value) with
           | Some different when not(B.equals B.f different)->incr changed
           | _->Queue.add (i,place) queue
         done;
         next_probe:=Unix.gettimeofday()+.0.5;
         progress ~details:["changed_places",`Int !changed;"stable_candidates",`Int(Queue.length queue)]
           "properties" (Some "stable_marking_variation");
         if Queue.is_empty queue then begin
           let verdict="StableMarking",`Bool false in
           Progress.verdict verdict;
           raise(Witnessed([verdict],Some(`Assoc["kind",`String "symbolic_variation_witnesses";
             "changed_places",`Int !changed])))
         end
       end in
   let relation_groups=if S.relation_partition_count model=0 then [] else
     ["relation_groups",`Int(S.relation_partition_count model)] in
   let fusion=["assignment_fusion",S.assignment_fusion_json model] in
   progress ~details:(fusion @ relation_groups) "solve" None;
   let image_cache_profile=
     if native && Sys.getenv_opt "MCC_PROFILE_IMAGE_CACHE"=Some "1" then begin
       let checkpoint=Progress.create ~filename:"image-cache-profile.json" ~started:start () in
       let relation=if config.relation="global" then begin
         checkpoint "solve" (Some "build_global_relation");
         let started=Unix.gettimeofday() in
         let relation=Symbolic.Deferred.force (S.global model) in
         let built=Unix.gettimeofday() in
         let details=["global_build_seconds",`Float(built-.started)] in
         checkpoint ~details "solve" (Some "count_global_nodes");
         let nodes=B.count_nodes relation in
         ("global_nodes",`Int nodes)::("global_count_seconds",`Float(Unix.gettimeofday()-.built))::details
       end else if S.relation_partition_count model=0 then relation_groups else
         let masks=S.relation_quantification_masks model |> List.sort_uniq compare in
         ("quantification_masks",`Int(List.length masks))::relation_groups in
       let before=Robdds.C68MT.stats() in
       let started=Unix.gettimeofday() in
       let next_sample=ref started in
       Some(fun ~force round->
         let now=Unix.gettimeofday() in
         if force || now >= !next_sample then begin
           next_sample:=now+.10.;
           let details=["round",`Int round;"symbolic_images",`Int (S.images model);
             "profiled_seconds",`Float(now-.started);
             "native",native_phase before (Robdds.C68MT.stats())] @ relation in
           checkpoint ~details "solve" None
         end)
     end else None in
   let shortcut_memory_skips=ref 0 and shortcut_time_skips=ref 0 in
   let resume_details=ref [] in
   let shortcut_budget_details ()=
     ["shortcut_memory_skips",`Int !shortcut_memory_skips;
      "shortcut_time_skips",`Int !shortcut_time_skips] in
   let sample_round round=round<=4 || round mod 16=0 in
   let on_round round=
     if sample_round round then begin
       let memory_details=match native_start with
         | None->[]
         | Some before->["native",native_phase before (Robdds.C68MT.stats())] in
       progress ~details:(
         ["symbolic_images",`Int (S.images model);
          "symbolic_skipped_images",`Int (S.skipped_images model);
          "symbolic_rounds",`Int (S.rounds model);
          "pending_peak_batches",`Int (S.queue_peak model)] @ S.block_power_metrics model @
          shortcut_budget_details () @ !resume_details @ fusion @ relation_groups @ memory_details)
         "solve" (Some ("round "^string_of_int round))
     end;
     Option.iter(fun sample->sample ~force:false round)image_cache_profile in
   let bfs_profile=match Sys.getenv_opt "MCC_PROFILE_BFS" with
     | Some value->value="1"
     | None->(not native || config.exam="ReachabilityDeadlock" ||
         (config.exam="StateSpace" && config.encoding="nupn" && config.relation="partitioned"))
         && Option.is_some(Progress.destination "bfs-profile.json") in
   let node_sample=ref [] in
   let profile=if bfs_profile then
     let checkpoint=Progress.create ~filename:"bfs-profile.json" ~started:start () in
     Some(S.create_bfs_profile(fun details->
       let native_details=match native_start with
         | None->
           let heap=(Gc.quick_stat()).heap_words in
           ["ocaml_heap_bytes",`Int(heap*(Sys.word_size/8))]
         | Some before->["native",native_phase before (Robdds.C68MT.stats())] in
       let details=("round",`Int (S.rounds model))::("symbolic_images",`Int (S.images model))::
         ("symbolic_skipped_images",`Int (S.skipped_images model))::
         ("overflow_predicates",`Int (S.overflow_predicates model))::
         ("overflow_static_pruned",`Int (S.overflow_static_pruned model))::
         (S.block_power_metrics model @ shortcut_budget_details () @ !resume_details @ details @ native_details @ table_details () @ !node_sample) in
       let phase,step= !profile_phase in
       checkpoint ~details phase step))
     else None in
   let ()=Option.iter(fun p->sample_bdd_progress:=(fun()->S.sample_bfs_profile_if_due p))profile in
   let on_states=
     if not bfs_profile || native || config.exam<>"StateSpace" then on_states else
     let next=ref 0. in
     fun states->
       on_states states;
       let now=Unix.gettimeofday() in
       if now>= !next then begin
         next:=now+.30.;
         let exception Sample_budget in
         let check_sample ()=check();if Unix.gettimeofday()>=now+.0.1 then raise Sample_budget in
         try
           let nodes=B.with_operation_check ~check:check_sample (fun()->B.count_nodes states) in
           node_sample:=["sampled_nodes",`Int nodes;"nodes_sample_round",`Int(S.rounds model)]
         with Sample_budget | Out_of_memory->()
       end in
   let profile_frontier=
     if native && Sys.getenv_opt "MCC_PROFILE_LIVE_ROOTS"=Some "1" then begin
       let next=ref 0. and samples=ref [] in
       let memory_file=try
         In_channel.with_open_text "/proc/self/cgroup" (fun ch->
           In_channel.input_lines ch |> List.find_map(fun line->
             if String.starts_with ~prefix:"0::/" line then
               Some("/sys/fs/cgroup"^String.sub line 3 (String.length line-3)^"/memory.current")
             else None))
         with Sys_error _->None in
       let i64 n=`Intlit(Int64.to_string n) in
       let early_gc=Sys.getenv_opt "MCC_C68MT_EARLY_GC"=Some "1" in
       let ocaml_gc=Sys.getenv_opt "MCC_C68MT_OCAML_GC"=Some "1" in
       let ocaml_threshold=Int64.of_int(Config.memory_bytes config.memory / 4) in
       let cgroup_bytes ()=match memory_file with
        | None->`Null
        | Some path->
          (try In_channel.with_open_text path (fun ch->
             i64(Int64.of_string(String.trim(In_channel.input_all ch))))
           with Sys_error _ | Failure _->`Null) in
       Some(fun reached frontier->
         let now=Unix.gettimeofday() in
         if now>= !next then begin
           next:=now+.30.;
           let stats=Robdds.C68MT.stats() in
           let memory=cgroup_bytes () in
           let count root=
             if Int64.mul stats.memory_bytes 5L >= Int64.mul stats.memory_limit 4L then `Null
             else try `Int(B.count_nodes root) with Out_of_memory->`Null in
           let reached_nodes=count reached and frontier_nodes=count frontier in
           let after=Robdds.C68MT.stats() in
           let collect_native=early_gc && Int64.mul after.memory_bytes 3L >= after.memory_limit in
           let collect_ocaml=ocaml_gc && after.memory_bytes>=ocaml_threshold in
           let collection=if collect_native || collect_ocaml then begin
             let started=Unix.gettimeofday() in
             let handles_before=Robdds.C_stats.live_handles() in
             Gc.full_major(); Gc.full_major();
             let handles_after=Robdds.C_stats.live_handles() in
             if collect_native then Robdds.C68MT.collect();
             let collected=Robdds.C68MT.stats() in
             `Assoc["seconds",`Float(Unix.gettimeofday()-.started);
               "forced_native",`Bool collect_native;
               "handles_before",`Int handles_before;"handles_after",`Int handles_after;
               "native_collections_after",i64 collected.collections;
               "native_nodes_before",i64 after.live_nodes;"native_nodes_after",i64 collected.live_nodes;
               "native_bytes_before",i64 after.memory_bytes;"native_bytes_after",i64 collected.memory_bytes;
               "cgroup_bytes_after",cgroup_bytes ()]
           end else `Null in
           let sample=`Assoc["round",`Int (S.rounds model);"elapsed_seconds",`Float(now-.start);
             "reached_nodes",reached_nodes;"frontier_nodes",frontier_nodes;
             "cgroup_bytes",memory;"native_bytes",i64 stats.memory_bytes;
             "native_limit",i64 stats.memory_limit;
             "native_nodes",i64 stats.live_nodes;"collections",i64 stats.collections;
             "collections_after_count",i64 after.collections;
             "forced_collection",collection;
             "sample_seconds",`Float(Unix.gettimeofday()-.now)] in
           samples:=sample::!samples;
           persist "bdd-roots-profile.json" (`List(List.rev !samples))
         end)
     end else None in
   let exception Deadlock_found of string list * Z.t array list in
   let on_frontier=
     if config.exam="ReachabilityDeadlock" && not config.diagnostics then
       Some(fun reached frontier->
         Option.iter(fun sample->sample reached frontier)profile_frontier;
         (* Limit the extra guard pass. The final check still covers all states. *)
         if sample_round (S.rounds model) then begin
           let target=S.deadlocks ~check model frontier in
           match S.witness ~check ~allow_incomplete:true model ~reached ~target with
           | None->()
           | Some(transitions,markings)->raise(Deadlock_found(transitions,markings))
         end)
     else match sample_fireability with
       | Some sample when config.strategy<>"chaining"->
         Some(fun reached frontier->
           Option.iter(fun profile->profile reached frontier)profile_frontier;
           sample reached)
       | _->profile_frontier in
   let and_exists_bounded=if native then Some B.and_exists_bounded else None in
   let explore_bounded=
     if native || (early_enabled && config.strategy="block-delta" && Config.local_relation config)
     then Some B.and_exists_bounded
     else None in
   let shortcut_variable_limit=
     if native then Config.variable_capacity Config.C68mt else Z.to_int Config.symbolic_variable_limit in
   let memory=Config.memory_bytes config.memory in
   let resident=Property_schedule.memory_reader () in
   let shortcut_memory ()=max (resident ()) ((Gc.quick_stat()).heap_words*(Sys.word_size/8)) in
   let optional_budget ~seconds ~growth run =
     let before=shortcut_memory () in
     if before>=memory/10*6 then (incr shortcut_memory_skips;None) else
     let limit=min (memory/10*8) (before+growth) in
     let deadline=Unix.gettimeofday()+.seconds in
     let next_sample=ref 0. in
     let exception Shortcut_time in
     let exception Shortcut_memory in
     let check_shortcut () =
       check();
       let now=Unix.gettimeofday() in
       if now>=deadline then raise Shortcut_time;
       if now>= !next_sample then begin
         next_sample:=now+.0.05;
         if shortcut_memory ()>=limit then raise Shortcut_memory
       end in
     try
       check_shortcut();
       let result=B.with_operation_check ~check:check_shortcut run in
       check_shortcut();
       if shortcut_memory ()>=limit then raise Shortcut_memory;
       result
     with
     | Shortcut_time->incr shortcut_time_skips;None
     | Shortcut_memory | Out_of_memory->
       incr shortcut_memory_skips;
       Gc.full_major();
       if native then Robdds.C68MT.collect();
       None in
   let shortcut_budget run=optional_budget ~seconds:1. ~growth:(min (memory/16) (512*1024*1024)) run in
   let saturation_budget run=optional_budget ~seconds:3. ~growth:(min (memory/8) (1024*1024*1024)) run in
   let resume_schema=
     if early_enabled && not native && Option.is_none population && restartable_profile config plan
     then Symbolic.restart_schema config plan else None in
   let checks_preserved=match !table_checkpoint,resume_schema with
     | Some(old,_,_),Some schema->Symbolic.restart_checks_preserved old schema
     | _->false in
   let resume,resume_closed=match !table_checkpoint with
     | None->None,None
     | Some _->
       let started=Unix.gettimeofday() in
       let identity=match !table_checkpoint,resume_schema with
         | Some(old,_,_),Some schema->
           Option.fold ~none:false ~some:(fun (mapping,_)->List.for_all(fun (a,b)->a=b)mapping)
             (Symbolic.restart_mapping old schema)
         | _->false in
       let seed,closed,closure_seconds=Fun.protect ~finally:(fun()->table_checkpoint:=None) (fun()->
         let seed=Option.bind resume_schema (fun schema->
           optional_budget ~seconds:(min 120. (config.timeout*.0.1)) ~growth:(memory/8)
             (fun()->B.restore_reached schema)) in
         let started=Unix.gettimeofday() in
         (* A failed optional transfer of block watermarks must not discard
            the already reencoded reachable set. *)
         let closed=if Option.is_some seed && checks_preserved then
           Option.map(fun schema->
             let groups=S.block_transition_ids model in
             let partial=Array.make (Array.length groups) None in
             progress "prepare" (Some "adaptive_block_resume");
             let on_root index epoch root=partial.(index)<-Some(epoch,root) in
             let complete=optional_budget ~seconds:(min 120. (config.timeout*.0.1)) ~growth:(memory/4)
               (fun()->B.restore_closed schema groups ~on_root) in
             if Option.is_none complete && shortcut_memory ()>=memory/10*6 then
               Array.fill partial 0 (Array.length partial) None;
             partial)resume_schema
           else None in
         seed,closed,Unix.gettimeofday()-.started) in
       let reused=Option.fold ~none:0 ~some:(Array.fold_left(fun n root->n+Bool.to_int(Option.is_some root))0)closed in
       resume_details:=["resumed_reachable",`Bool(Option.is_some seed);
         "resume_identity_mapping",`Bool identity;
         "resume_verified",`Bool (Option.is_some seed && checks_preserved);
         "resume_closed_blocks",`Int reused;
         "resume_total_blocks",`Int (Array.length(S.block_transition_ids model));
         "resume_closure_seconds",`Float closure_seconds;
         "resume_seconds",`Float(Unix.gettimeofday()-.started)];
       progress ~details:!resume_details "prepare" (Some "adaptive_reachability_resume");
       seed,closed in
   let reached_checkpoint=ref None in
   let closed_checkpoint=Hashtbl.create 32 in
   let on_verified=Option.map(fun _ states->reached_checkpoint:=Some states)resume_schema in
   let on_block_closed=Option.map(fun _ index transition_ids epoch root->
     Hashtbl.replace closed_checkpoint index Symbolic.{transition_ids;epoch;root})resume_schema in
   let intersects=if native then None else Some B.intersects in
   let close_below=if not native && early_enabled && config.strategy="block-delta" then
     Some B.close_below else None in
   let exact_transfer_domain=
     if not early_enabled || config.exam<>"ReachabilityCardinality" then None else
     Option.bind (Petri.connected_unit_transfers ~check net) (fun total->
       if not(Array.for_all(fun bound->Z.geq bound total)(S.bounds model)) then None else
       let exception Domain_budget in
       let deadline=Unix.gettimeofday()+.min 5. (config.timeout*.0.05) in
       let check_domain ()=check();if Unix.gettimeofday()>=deadline then raise Domain_budget in
       let conjoin a b =
         check_domain();
         match probe_and a b with
         | Some joined->joined
         | None->raise Domain_budget in
       (* Every distribution of the conserved tokens can be reached by
          moving each token along a path in the strongly connected graph. *)
       try
         progress "solve" (Some "exact_unit_transfer_domain");
         let domain=B.with_operation_check ~check:check_domain (fun()->
           S.token_sum_domain ~check:check_domain ~conjoin model total) in
         check_domain();
         Option.map(fun domain->domain,total)domain
       with
       | Domain_budget->None
       | Out_of_memory | Error(Out_of_memory,_)->
         Gc.full_major();if native then Robdds.C68MT.collect();None) in
   let backward_verdicts=if Option.is_some exact_transfer_domain then None else
     match config.exam,S.reduction model with
     | ("ReachabilityCardinality"|"ReachabilityFireability"|"CTLCardinality"|"CTLFireability"),Some reduction
       when not config.diagnostics &&
         Array.for_all2 (||) (Reduction.certified reduction) (Reduction.invariant_bounds reduction) ->
       let strategies=ref [] in
       let additional_sums=match sum_cap,population with
         | Some total,None->[Array.init (Array.length net.places) Fun.id,total]
         | _->[] in
       let simplify=if config.bounds="certified" then
         Property.simplify_reachable ~ctl:true ~certify_monotone:early_enabled ~additional_sums ~check net reduction
         else Fun.id in
       let bounded_forward_witness ~check target =
         let exception Probe_budget in
         let deadline=Unix.gettimeofday()+.min 20. (max 1. (config.timeout*.0.01)) in
         let check_probe ()=check();if Unix.gettimeofday()>deadline then raise Probe_budget in
         let initial=S.initial model in
         let rec explore depth reached frontier =
           check_probe();
           let targets=P.evaluate ~check:check_probe model frontier target in
           if not(B.equals B.f targets) then
             S.witness ~check:check_probe model ~reached ~target:targets
           else if depth>=32 then None
           else
             let next=B.(&&&) (S.post ~check:check_probe model frontier) (B.not' reached) in
             if B.equals B.f next then None
             else explore (depth+1) (B.(|||) reached next) next in
         try explore 0 initial initial with
         | Probe_budget->None
         | Out_of_memory->Gc.full_major();if native then Robdds.C68MT.collect();None in
       let deadlock_witness=lazy(
         let exception Probe_budget in
         let deadline=Unix.gettimeofday()+.90. in
         let check_probe ()=check();if Unix.gettimeofday()>deadline then raise Probe_budget in
         let symbolic ()=
           let initial=S.initial model in
           let rec explore depth reached frontier =
             check_probe();
             let target=S.deadlocks ~check:check_probe model frontier in
             if not(B.equals B.f target) then
               S.witness ~check:check_probe model ~reached ~target
               |> Option.map(fun (path,markings)->path,List.hd(List.rev markings))
             else if depth=24 then None
             else
               let next=B.(&&&) (S.post model frontier) (B.not' reached) in
               if B.equals B.f next then None
               else explore (depth+1) (B.(|||) reached next) next in
           explore 0 initial initial in
         let witness=try
           match Explicit.sample_deadlocks ~check:check_probe ~samples:512 ~steps:64 net
                 |> Seq.find_map (fun (steps,marking)->Some(List.rev_map fst steps,marking)) with
           | Some _ as witness->witness
           | None->
             if native then begin Gc.full_major();Robdds.C68MT.collect() end;
             symbolic ()
         with Probe_budget->None in
         Option.map(fun (path,marking)->
           if Array.exists(fun event->Petri.enabled event marking)net.transitions then
             fail Internal_error "CTL deadlock witness has an enabled transition";
           `List(List.map(fun id->`String id)path))witness) in
       let rec deadlock_verdict = function
         | Property.AG condition when simplify (Property.at_deadlock condition)=Property.False ->Some false
         | Property.EF target when simplify (Property.at_deadlock target)=Property.True ->Some true
         | Property.Neg child->Option.map not (deadlock_verdict child)
         | _->None in
       let formulas=Lazy.force reachability_properties in
       let fixedpoint_resumes=ref 0 in
       let report_fixedpoint id operator iteration resolution=
         if resolution="resumed" then incr fixedpoint_resumes;
         progress ~details:["fixedpoint_operator",`String operator;
           "fixedpoint_resumes",`Int !fixedpoint_resumes;
           "fixedpoint_iteration",`Int iteration;"fixedpoint_resolution",`String resolution]
           "properties" (Some id) in
       let domain_cache=P.create_domain_cache model in
       let exception Probe_expired in
       let probe (property:Property.t) =
         let remaining=max 0. (config.timeout-.(Unix.gettimeofday()-.start)) in
         let deadline=Unix.gettimeofday()+.min 0.5 (remaining*.0.01) in
         let check_probe ()=check();if Unix.gettimeofday()>=deadline then raise Probe_expired in
         try
           check_probe();
           let formula=simplify property.formula in
           let answer=B.with_operation_check ~check:check_probe (fun()->
             P.holds_initial_from_domain ~cache:domain_cache ?and_exists_bounded ~check:check_probe
               ~on_fixedpoint:(report_fixedpoint property.id) model formula) in
           strategies:=`Assoc["property",`String property.id;
             "strategy",`String "bounded-demand-directed-fixedpoint"]::!strategies;
           Some(Property_result.publish (property.id,`Bool answer))
         with Probe_expired | Property_schedule.Slice (Property_schedule.Time | Work)->None
            | Out_of_memory | Error(Out_of_memory,_)->
              P.clear_domain_cache domain_cache;
              Gc.full_major();
              if native then Robdds.C68MT.collect();
              None in
       let solve_property ~check (property:Property.t)=
         let formula=simplify property.formula in
         progress ~details:["simplified",`Bool(formula<>property.formula)]
           "properties" (Some property.id);
         let terminal=if config.bounds<>"certified" || Option.is_some population then None else
           Option.bind (deadlock_verdict formula) (fun verdict->
             Option.map(fun trace->verdict,trace)(Lazy.force deadlock_witness)) in
         match terminal with
         | Some(answer,trace)->
           strategies:=`Assoc["property",`String property.id;
             "strategy",`String "verified_deadlock_witness";"transitions",trace]::!strategies;
           Property_result.publish (property.id,`Bool answer)
         | None->
           let counterexample=match Property.fireability_witness formula with
             | Some(target,false)->bounded_forward_witness ~check target
             | _->None in
           (match counterexample with
            | Some(transitions,_)->
              strategies:=`Assoc["property",`String property.id;
                "strategy",`String "bounded_forward_counterexample";
                "depth",`Int(List.length transitions)]::!strategies;
              Property_result.publish (property.id,`Bool false)
            | None->match P.holds_initial_coi ~check model formula with
              | Some(answer,details)->strategies:=`Assoc["property",`String property.id;"coi",details]::!strategies;
                Property_result.publish (property.id,`Bool answer)
              | None->strategies:=`Assoc["property",`String property.id;
                  "strategy",`String "demand-directed-ctl-fixedpoint"]::!strategies;
                Property_result.publish (property.id,`Bool(P.holds_initial_from_domain ~cache:domain_cache
                  ?and_exists_bounded ~check
                  ~on_fixedpoint:(report_fixedpoint property.id) model formula))) in
       let probes=List.map(fun property->property,probe property)formulas in
       let reclaim ()=Gc.full_major();if native then Robdds.C68MT.collect() in
       let defer (p:Property.t) round why =
         let reason=match why with Property_schedule.Time->"time"
           | Work->"work"
           | Memory->P.clear_domain_cache domain_cache;"memory" in
         progress ~details:["pass",`Int round;"reason",`String reason;
           "fixedpoint_resumes",`Int !fixedpoint_resumes]
           "properties" (Some ("deferred "^p.id)) in
       let verdicts=Property_schedule.solve ~retry_work:early_enabled ~wide_slices:true
         ~check ~deadline:(start+.config.timeout)
         ~memory:(Config.memory_bytes config.memory) ~reclaim ~defer probes (fun ~check property->
           B.with_operation_check ~check (fun()->solve_property ~check property)) in
       Some (verdicts,`List(List.rev !strategies),P.domain_cache_hits domain_cache)
     | _->None in
   let preparation=ref [] in
   let ltl_profile=if List.mem config.exam ["LTLCardinality";"LTLFireability"] &&
       (Sys.getenv_opt "MCC_PROFILE_LTL"=Some "1" ||
        (early_enabled && Option.is_some(Progress.destination "ltl-profile.json"))) then
     let checkpoint=Progress.create ~filename:"ltl-profile.json" ~started:start () in
     Some(fun details->checkpoint ~details:(("preparation",`List(List.rev !preparation))::details) "properties" (Some "ltl"))
     else None in
   let native_status=ref [] and next_sample=ref 0. and next_collection=ref 0. in
   let forced_collections=ref 0 in
   let memory_status ()=
     let heap=Int64.mul (Int64.of_int (Gc.quick_stat()).heap_words)
       (Int64.of_int(Sys.word_size/8)) in
     ["rss_bytes",`Int(Property_schedule.resident_bytes ());
      "ocaml_heap_bytes",`Intlit(Int64.to_string heap)] @
     (if native then !native_status else table_details ()) in
   let sample_memory ?(force=false) ()=
     let now=Unix.gettimeofday() in
     if native && (force || now>= !next_sample) then begin
       next_sample:=now+.2.;
       let before=Robdds.C68MT.stats() in
       let heap_bytes=Int64.mul (Int64.of_int (Gc.quick_stat()).heap_words)
         (Int64.of_int(Sys.word_size/8)) in
       let collect=not force && now>= !next_collection &&
         (before.memory_bytes>=Int64.div before.memory_limit 2L ||
          heap_bytes>=Int64.of_int(Config.memory_bytes config.memory / 8)) in
       let after=if collect then begin
         next_collection:=now+.30.;
         Gc.full_major();
         Robdds.C68MT.collect();
         incr forced_collections;
         Robdds.C68MT.stats()
       end else before in
       let i64 n=`Intlit(Int64.to_string n) in
       native_status:=["native_memory",`Assoc[
         "bytes",i64 after.memory_bytes;"limit",i64 after.memory_limit;
         "live_nodes",i64 after.live_nodes;"collections",i64 after.collections;
         "forced_collections",`Int !forced_collections;
         "ocaml_heap_bytes",i64 heap_bytes]]
     end in
   let check_ltl ()=check();sample_memory() in
   let reclaim ()=Gc.full_major();if native then Robdds.C68MT.collect();sample_memory ~force:true () in
   let snapshot_domain phase =
     Option.iter(fun emit->
       try
         sample_memory ~force:true ();
         let sample=`Assoc(("phase",`String phase)::memory_status ()) in
         preparation:=sample::!preparation;
         emit ["current",sample;"completed",`List []]
       with Out_of_memory | Sys_error _ | Unix.Unix_error _->())ltl_profile in
   let reached,early=match exact_transfer_domain with
   | Some(domain,_)->Some domain,None
   | None when ltl_on_the_fly->
     progress "solve" (Some "ltl_product_on_the_fly");
     snapshot_domain "before_domain";
     let domain=match S.domain model with
       | value->snapshot_domain "after_domain";value
       | exception exn->
         let backtrace=Printexc.get_raw_backtrace () in
         snapshot_domain "domain_interrupted";
         Printexc.raise_with_backtrace exn backtrace in
     Some domain,None
   | None->match backward_verdicts with
   | Some (verdicts,strategies,cache_hits)->None,Some (`Verdicts(verdicts,Some(`Assoc[
       "kind",`String "property-directed-backward-fixpoints";
       "properties",`Int(List.length verdicts);"strategies",strategies;
       "domain_cache_hits",`Int cache_hits])))
   | None->try
       profile_phase:=("solve",Some "explore");
       Some(S.explore ~check ~on_round ~on_states ?on_frontier ?and_exists_bounded:explore_bounded
         ?resume ~resume_verified:checks_preserved ?resume_closed ?on_verified ?on_block_closed ?intersects ?close_below
         ~shortcut_budget ~saturation_budget ~shortcut_variable_limit
         ~on_bound_exceeded:(fun witness->raise(Bound.Overflow witness)) ?profile model),None
     with
     | Bound.Overflow _ as error->
       (match resume_schema,!reached_checkpoint with
        | Some schema,Some root->
          B.save_reached schema root (Hashtbl.to_seq_values closed_checkpoint |> List.of_seq)
        | _->());
       raise error
     | Witnessed(verdicts,proof)->None,Some (`Verdicts(verdicts,proof))
     | Deadlock_found(transitions,markings)->None,Some (`Deadlock(transitions,markings)) in
   Hashtbl.clear closed_checkpoint;
   reached_checkpoint:=None;
   let solved=Unix.gettimeofday() in
   Option.iter(fun p->S.sample_bfs_profile p solved)profile;
   Option.iter(fun sample->sample ~force:true (S.rounds model))image_cache_profile;
   let native_solve=match native_start with
     | Some before->native_phase before (Robdds.C68MT.stats())
     | None->`Null in
   let exploration=S.metrics_json model in
   let deadlock_states=lazy(S.deadlocks ~check model (Option.get reached)) in
   let ltl_diagnostics=ref `Null and trace=ref `Null and diagnostics_seconds=ref 0. in
   let deadlock_verdict get_witness =
     let started=Unix.gettimeofday() in
     let witness=get_witness() in
     trace:=(match witness with None->`Null | Some(transitions,markings)->
       let original,transitions,markings=match population with
         | None->net,transitions,markings
         | Some quotient->
           let transitions,markings=Population.lift ~check quotient transitions in
           quotient.original,transitions,markings in
       let final=List.hd(List.rev markings) in
       if Array.exists(fun event->check();Petri.enabled event final)original.transitions then
         fail Internal_error "deadlock witness has an enabled transition";
       deadlock_trace transitions markings);
     diagnostics_seconds:=Unix.gettimeofday()-.started;
     ["deadlock",`Bool(Option.is_some witness)] in
   progress "properties" None;
   let verdicts=match early with
   | Some (`Verdicts(verdicts,_))->verdicts
   | Some (`Deadlock witness)->deadlock_verdict (fun()->Some witness)
   | None->
     let reached=Option.get reached in
     match config.exam with
   | "StateSpace"->[]
   | "ReachabilityDeadlock"->
     deadlock_verdict (fun()->S.witness ~check model ~reached ~target:(Lazy.force deadlock_states))
   | "OneSafe" | "StableMarking" | "QuasiLiveness" | "Liveness" as exam->
     if exam="StableMarking" then progress "properties" (Some "stable_marking_reachable_set");
     let verdict=match generic_formula with
     | Some formula->
       Property.validate net formula;
       if exam="StableMarking" then begin
         (* A colored place is stable when its total is invariant.
            Each disjunct produced by the importer is a top-level AG. *)
         let rec holds = function
           | Property.Or formulas->List.exists holds formulas
           | formula->P.holds_initial ~check model reached formula in
         holds formula
       end else P.holds_initial ~check model reached formula
     | None->match exam with
     | "OneSafe" ->
       let certified=match S.reduction model with
         | Some reduction->Reduction.certified reduction
         | None->Array.make (Array.length net.places) false in
       let bounds=S.bounds model in
       Array.find_mapi(fun i _->
         check();
         if not(Option.fold ~none:false ~some:(fun q->q.Population.population_places.(i))population)
         && not(certified.(i) && Z.leq bounds.(i) Z.one)
         && B.(not(equals f (reached &&& not'(S.bits_le (S.token_bits model i) Z.one))))
         then Some () else None) net.places=None
     | "StableMarking" ->Array.find_mapi(fun i (p:Petri.place)->
       check();
       if B.equals reached B.(reached &&& S.token_value model i p.initial)
       then Some () else None)net.places<>None
     | _ ->Array.for_all(fun (tr:Petri.transition)->
       let f=Property.EF(Property.Fireable[tr.id]) in
       let f=if exam="Liveness" then Property.AG f else f in
       P.holds_initial ~check model reached f) net.transitions in
     [exam,`Bool verdict]
   | "LTLCardinality" | "LTLFireability" ->
     let path=match properties with None->fail Invalid_input "--properties is required" | Some p->p in
     let ltl_progress step=progress "properties" (Some step) in
     let verdicts,diagnostics=Temporal.solve ~check:check_ltl ~progress:ltl_progress ?profile:ltl_profile ?population
       ~automatic:early_enabled
       ~deadline:(start+.config.timeout) ~reclaim ~with_operation_check:B.with_operation_check
       ?and_exists_bounded
       ~memory_status:(fun ()->sample_memory ~force:true ();memory_status ())
       ~on_the_fly:ltl_on_the_fly ~skip:(List.map fst !early_ltl) model reached path in
     ltl_diagnostics:=diagnostics;List.rev_append !early_ltl verdicts
   | "UpperBounds" ->
     let queries=Lazy.force bound_queries in
     let unresolved=List.filter(fun (id,_)->not(List.mem_assoc id bound_witnesses))queries in
     let computed=P.upper_bounds ~on_result:publish_bound ~check model reached unresolved in
     (if bound_witnesses=[] then computed else
        List.map(fun (id,_)->id,match List.assoc_opt id bound_witnesses with
          | Some(bound,_)->bound
          | None->List.assoc id computed)queries)
     |> List.map(fun (id,bound)->id,`String(Z.to_string bound))
   | "CTLCardinality" | "CTLFireability" | "ReachabilityCardinality" | "ReachabilityFireability" ->
     List.map(fun (p:Property.t)->
       let answer=match exact_transfer_domain,Property.cardinality_witness p.formula with
         | Some _,Some(target,when_reachable)->
           if B.equals B.f (P.evaluate ~check model reached target) then not when_reachable
           else when_reachable
         | _->P.holds_initial ~check model reached p.formula in
       Property_result.publish (p.id,`Bool answer)) (Lazy.force reachability_properties)
     | exam->fail Unsupported ("exam "^exam^"; verified conversion/product unavailable") in
   let verdicts=verdicts |> List.map Property_result.of_verdict |> Property_result.to_verdicts in
   List.iter Progress.verdict verdicts;
   let count_start=Unix.gettimeofday() in
   let weighted_count=if config.exam<>"StateSpace" then None else Option.bind population (fun quotient->
     if not quotient.Population.countable then None else Some(
     let module Count=Population.Count(B) in
     let coordinate place n=S.token_value model place (Z.of_int n) in
     Count.create ~check quotient ~coordinate
       ~count:(fun set->Z.of_string(B.count_exact (S.vars model) set)))
   ) in
   let reached_for_count=if config.exam<>"StateSpace" || ltl_on_the_fly then None else reached in
   let state_space_metrics reached =
     let metric_done name value=
       Progress.exact_metric name (`String(Z.to_string value));
       value in
     let metric_max bits upper =
       let lo=ref Z.zero and hi=ref upper in
       while Z.lt !lo !hi do
         check();
         let mid=Z.div (Z.add !lo !hi) (Z.of_int 2) |> Z.succ in
         let at_least= B.not' (S.bits_le bits (Z.pred mid)) in
         if B.equals B.(reached &&& at_least) B.f then hi:=Z.pred mid else lo:=mid
       done; !lo in
     progress "count_exact" (Some "max_token_in_place");
     let place_bits=Array.mapi(fun i _->S.token_bits model i)net.places in
     let max_in_place=match Hashtbl.find_opt state_space_proofs "max_token_in_place" with
       | Some value->value
       | None->Array.mapi(fun i bits->
           metric_max bits (S.bounds model).(i))place_bits
         |> Array.fold_left Z.max Z.zero |> metric_done "max_token_in_place" in
     progress "count_exact" (Some "transitions");
     let guards=Hashtbl.create 128 in
     Array.iter(fun (tr:Petri.transition)->
       check();
       let count=Option.value ~default:0 (Hashtbl.find_opt guards tr.pre) in
       Hashtbl.replace guards tr.pre (count+1)
     )net.transitions;
     let transition_count=Hashtbl.fold(fun guard multiplicity total->
       check();
       let enabled=List.map(fun (place,needed)->
         B.not'(S.bits_le place_bits.(place) (Z.pred needed)))guard in
       let markings=B.(reached &&& S.all enabled) in
       let count=match weighted_count with
         | None->Z.of_string(B.count_exact (S.vars model) markings)
         | Some count->count markings in
       Z.add total (Z.mul count (Z.of_int multiplicity)))guards Z.zero |> metric_done "transitions" in
     progress "count_exact" (Some "max_token_per_marking");
     let places=Array.to_list(Array.map(fun (place:Petri.place)->place.id)net.places) in
     let max_per_marking=match Hashtbl.find_opt state_space_proofs "max_token_per_marking" with
       | Some value->value
       | None->
         (match P.upper_bounds ~check model reached ["max_token_per_marking",places] with
          | [_,value]->metric_done "max_token_per_marking" value
          | _->assert false) in
     (transition_count,max_per_marking,max_in_place) in
   let states,counting,counted,space_metrics=match reached_for_count with
     | None->`Null,`Null,count_start,None
     | Some reached->
       progress "count_exact"(Some "states");
       let states=match weighted_count with
         | None->B.count_exact (S.vars model) reached
         | Some count->Z.to_string(count reached) in
       if config.exam="StateSpace" then Progress.exact_metric "states" (`String states);
       check();let states_counted=Unix.gettimeofday() in
       let state_space_metrics=if config.exam="StateSpace" then Some(state_space_metrics reached)
         else None in
       let counted=Unix.gettimeofday() in
       `String states,
       `Assoc["states",`Float(states_counted-.count_start);
         "state_space_metrics",`Float(counted-.states_counted)],
       counted,state_space_metrics in
   progress "diagnostics" None;
   let i64 n=`Intlit(Int64.to_string n) in
   let native_stats,native_peak=
     if not native then `Null,`Null else
     let stats=Robdds.C68MT.stats() in
     `Assoc["memory_bytes",i64 stats.memory_bytes;"peak_bytes",i64 stats.peak_bytes;
       "memory_limit",i64 stats.memory_limit;"collections",i64 stats.collections;"gc_ns",i64 stats.gc_ns;
       "operations",i64 stats.operations;"live_nodes",i64 stats.live_nodes;"tasks",i64 stats.tasks;
       "helped_tasks",i64 stats.helped_tasks;"refused_reservations",i64 stats.refused_reservations;
       "workers",`List(Array.to_list(Array.map(fun (w:Robdds.C68MT.worker_stats)->`Assoc[
         "cpu_id",`Int w.cpu_id;"cpu_ns",i64 w.cpu_ns;"executed_tasks",i64 w.executed_tasks])stats.worker_stats))],
     i64 stats.peak_bytes in
   check();let finished=Unix.gettimeofday() in
   let proof=match early,exact_transfer_domain with
     | Some (`Verdicts(_,Some proof)),_->["proof",proof]
     | _,Some(_,total)->["proof",`Assoc["kind",`String "exact_unit_transfer_domain";
         "conserved_tokens",`String(Z.to_string total);"places",`Int(Array.length net.places)]]
     | _->[] in
   let state_space_fields=match space_metrics with
     | None->[]
     | Some(transitions,max_per_marking,max_in_place)->[
       "transitions",`String(Z.to_string transitions);
       "max_token_per_marking",`String(Z.to_string max_per_marking);
       "max_token_in_place",`String(Z.to_string max_in_place)] in
   with_history (`Assoc(selection @ proof @ table_details () @ !resume_details @ ["implementation",`String(Config.backend_name backend);"states",states] @ state_space_fields @ ["verdicts",`Assoc verdicts;
     "reachability_complete",`Bool(Option.is_some reached && not ltl_on_the_fly);
     "trace",!trace;
     "ltl",!ltl_diagnostics;
     "converter_lock_sha256",(if Sys.file_exists "data_mcc/converters.json" then `String(Hash.sha "data_mcc/converters.json") else `Null);
     "variables",`Int (S.required_variables model);"state_variables",`Int(List.length (S.vars model));
     "counting",counting;
     "preparation",`Assoc(List.map(fun(name,seconds)->name,`Float seconds)(S.preparation_timings model));
     "exploration",exploration;"symbolic_total",S.metrics_json model;
     "reduction",(match S.reduction model with None->`Null | Some r->
       Reduction.to_json ~required:(Z.of_int (S.required_variables model)) ~capacity:(Config.variable_capacity backend) net r);
     "nodes",`Null;
     "nodes_source",`Null;
     "native_stats",native_stats;"native_solve",native_solve;
     "native_peak_bytes",native_peak;
     "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(prepared-.parsed);"solve",`Float(max 0.(solved-.prepared-.(S.node_seconds model)));"properties",`Float(max 0. (count_start-.solved-. !diagnostics_seconds));"diagnostics",`Float(!diagnostics_seconds+.(S.node_seconds model)+.finished-.counted);"count_exact",`Float(counted-.count_start)]]))
   in
   with_budget run
   in
   let rec attempt ?(allow_population=true) floors =
     progress "prepare" None;
     let prepare_progress step=progress "prepare" (Some step) in
     if config.auto_strat then prepare_progress "auto_strategy";
     let select ()=
       let certified_sums=Option.to_list(Option.map(fun limit->Marking_facts.{
         terms=List.init(Array.length net.Petri.places)(fun p->p,Z.one);limit;exact=false})!working_sum_cap) in
       Auto_strategy.select ~check ~progress:prepare_progress ?floor_bounds:floors
         ~certified_bounds:!working_bounds ~certified_sums
         ?pending_properties:(Option.map List.length prefiltered_ids)
         ?pending_ids:prefiltered_ids
         ?properties ?generic_formula ?colored_model_path:paired_model
         ~allow_population net config in
     let selected=select() in
     (* Give the inexpensive extrema proofs a chance before allocating a
        ROBDD. A newly certified tighter domain triggers a single new
        preparation, with all facts confined to this solver invocation. *)
     let selected=match selected with
       | (Auto_strategy.Symbolic_plan(_,Symbolic.Reduced(reduction,_,_),_)
         | Auto_strategy.Symmetric_plan(_,Symbolic.Reduced(reduction,_,_),_,_,_,None))
         when early_enabled && config.exam="StateSpace" && not !state_space_probe_done->
         state_space_probe_done:=true;
         let changed=ref false in
         let limit=if Reduction.completed_invariants reduction>0 then 20. else 2. in
         let timeout=min limit (max 0. (start+.config.timeout-.Unix.gettimeofday())*.0.03) in
         let deadline=Unix.gettimeofday()+.timeout in
         let exception Probe_expired in
         let check_probe ()=check();if Unix.gettimeofday()>=deadline then raise Probe_expired in
         let on_result id value path=
           Hashtbl.replace state_space_proofs id value;
           Progress.exact_metric id (`String(Z.to_string value));
           record_state_space_witness net state_space_witnesses id value path;
           if id="max_token_in_place" && Array.exists(fun bound->Z.gt bound value)(Reduction.bounds reduction) then begin
             working_bounds:=Array.to_list(Array.map(fun(p:Petri.place)->p.id,value)net.places)@ !working_bounds;
             changed:=true
           end;
           if id="max_token_per_marking" && Option.fold ~none:true ~some:(fun old->Z.gt old value)!working_sum_cap then begin
             working_sum_cap:=Some value;changed:=true
           end in
         progress "properties" (Some "certified_state_space_extrema");
         (try ignore(Explicit.state_space_witnesses ~check:check_probe ~timeout ~on_result net reduction)
          with Probe_expired->());
         if !changed then begin progress "prepare" (Some "state_space_proof_refinement");select() end else selected
       | _->selected in
     let selected=if config.auto_strat then
       reserve_restart_selection ~check ?previous:!previous_reservation selected
       else selected in
     let selected,preserved_order=match !table_checkpoint with
       | None->selected,false
       | Some(schema,_,_)->align_restart_selection ~check schema selected in
     if preserved_order then begin
       (match !bound_history with
        | `Assoc fields::rest->
          bound_history:=`Assoc(("resume_order_preserved",`Bool true)::List.remove_assoc "resume_order_preserved" fields)::rest
        | _->());
       persist_history()
     end;
     previous_reservation:=selection_restart_schema selected;
     (match selected with
      | Auto_strategy.Symmetric_plan(_,_,_,_,symmetry,_)->
        bound_local_families:=List.filter(fun family->family.Symmetry.local)symmetry.families
      | _->());
     let selected_variables=match selected with
       | Auto_strategy.Symbolic_plan(_,plan,_) | Auto_strategy.Symmetric_plan(_,plan,_,_,_,_)->
         Symbolic.required_variables plan
       | _->Z.zero in
     let selection=if config.auto_strat then begin
         let choice=Auto_strategy.describe_selection ~net ?properties selected in
         strategy_history:=choice::!strategy_history;
         persist "auto-strategy-history.json" (strategy_history_json());
         ["auto_strategy",choice]
       end else [] in
     let live_variables=if Z.sign selected_variables>0 && Z.fits_int selected_variables then
       ["variables",`Int(Z.to_int selected_variables)] else [] in
     let report ?(details=[]) phase step=
       progress ~details:(selection @ live_variables @ grid_details @ details) phase step in
     if config.auto_strat then report "prepare" (Some "strategy_selected");
     match selected with
     | Auto_strategy.Symmetric_plan(_,_,_,_,_,Some population)
       when config.exam="StateSpace" && not population.Population.countable ->
       attempt ~allow_population:false floors
     | Auto_strategy.Marked_graph(_,certificate) ->
       let started=Unix.gettimeofday() in
       let proof=Marked_graph_liveness.to_json net certificate in
       report ~details:["proof",proof] "properties" (Some "marked_graph_liveness");
       check();
       with_history (`Assoc(selection @ [
         "implementation",`String "marked_graph";"states",`Null;"deadlocks",`Null;
         "verdicts",`Assoc[config.exam,`Bool(Marked_graph_liveness.verdict certificate)];
         "reachability_complete",`Bool false;"proof",proof;
         "trace",`Null;"nodes",`Null;"variables",`Int 0;"state_variables",`Int 0;
         "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(started-.parsed);
           "solve",`Float 0.;"properties",`Float(Unix.gettimeofday()-.started);"count_exact",`Float 0.]]))
     | Auto_strategy.Combinatorial(_,ring) ->
       multispace_fallback "combinatorial_strategy_selected";
       let counting=Unix.gettimeofday() in
       report "count_exact" (Some "paired_transfer_ring");
       let states,deadlocks=Paired_transfer_ring.count ~check ring in
       check();
       with_history (`Assoc(selection @ [
         "implementation",`String "combinatorial";"states",`String(Z.to_string states);
         "deadlocks",`String(Z.to_string deadlocks);"verdicts",`Assoc[];
         "reachability_complete",`Bool true;"proof",Paired_transfer_ring.proof ring;
         "trace",`Null;"nodes",`Null;"variables",`Null;
         "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(counting-.parsed);
           "solve",`Float 0.;"properties",`Float 0.;"count_exact",`Float(Unix.gettimeofday()-.counting)]]))
     | (Auto_strategy.Symbolic_plan(profile,plan,_)
       | Auto_strategy.Symmetric_plan(profile,plan,_,_,_,_)) ->
       let population=match selected with
         | Auto_strategy.Symmetric_plan(_,_,_,_,_,population)->population
         | _->None in
       let global_backend=lazy(if cooperative_ctl then Config.Table
         else Config.backend (Symbolic.required_variables plan)) in
       let global () =
           (* Interface_space currently returns only states and deadlocks, so it
              cannot provide the complete MCC StateSpace tuple.  Do not spend
              time discovering a partition that must be discarded. *)
           let interface = None in
           match interface with
           | Some interface when config.exam<>"StateSpace" &&
               (Z.gt selected_variables Config.symbolic_variable_limit ||
                Interface_space.profitable interface)->
             let layout=Interface_space.diagnostics interface in
             let prepared=Unix.gettimeofday() in
             let fallback_json=Option.fold ~none:`Null ~some:(fun step->`String step) in
             let interface_progress (checkpoint:Interface_space.checkpoint) =
               progress ~details:(live_variables @ grid_details @ ["interface",`Assoc(layout @
                 ["round",`Int checkpoint.round;"phase",`String checkpoint.phase;
                  "peak_interned_nodes",`Int checkpoint.peak_interned_nodes;
                  "nodes_allocated",`Int checkpoint.nodes_allocated;
                  "frontier_interface_markings",`Int checkpoint.frontier_interface_markings;
                  "interned_values",`Int checkpoint.interned_values;
                  "reused_interface_slices",`Int checkpoint.reused_interface_slices;
                  "canonicalized_interface_outputs",`Int checkpoint.canonicalized_interface_outputs;
                  "skipped_symmetric_outputs",`Int checkpoint.skipped_symmetric_outputs;
                  "histogram_classes",`List(List.map (fun size->`Int size) checkpoint.histogram_classes);
                  "encoding_trials",`List checkpoint.encoding_trials;
                  "local_closures",`List checkpoint.local_closures;
                  "action_profiles_built",`Int checkpoint.action_profiles_built;
                  "action_profiles_reused",`Int checkpoint.action_profiles_reused;
                  "saturation_fallback",fallback_json checkpoint.saturation_fallback])])
                 "solve" (Some "interface_decision_diagram") in
             let result=Interface_space.solve ~check ~memory:(Config.memory_bytes config.memory)
               ~encoding:(if Interface_space.prefer_histograms interface then Histograms else Auto)
               ~progress:interface_progress interface in
             with_history (`Assoc(selection @ [
               "implementation",`String "interface_mdd";
               "states",`String(Z.to_string result.states);"deadlocks",`String(Z.to_string result.deadlocks);
               "verdicts",`Assoc[];"reachability_complete",`Bool true;"trace",`Null;
               "variables",`Null;"nodes",`Int result.nodes;
               "interface",`Assoc(layout @ ["rounds",`Int result.rounds;"peak_interned_nodes",`Int result.peak_interned_nodes;
                 "reused_interface_slices",`Int result.reused_interface_slices;
                 "canonicalized_interface_outputs",`Int result.canonicalized_interface_outputs;
                 "skipped_symmetric_outputs",`Int result.skipped_symmetric_outputs;
                 "histogram_classes",`List(List.map (fun size->`Int size) result.histogram_classes);
                 "encoding_trials",`List result.encoding_trials;
                 "local_closures",`List result.local_closures;
                 "action_profiles_built",`Int result.action_profiles_built;
                 "action_profiles_reused",`Int result.action_profiles_reused;
                 "saturation_fallback",fallback_json result.saturation_fallback]);
               "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float(prepared-.parsed);
                 "solve",`Float(Unix.gettimeofday()-.prepared)]]))
           | _->solve profile ~selection ~progress:report ~population (Lazy.force global_backend) plan in
       let run () =
         if config.exam<>"StateSpace" || config.multispace="off" then global ()
         else if Option.is_some population || Option.is_some generic_formula then begin
           multispace_fallback "requires_original_pt_markings";
           global ()
         end else begin
           report "prepare" (Some "multispace_certification");
           match Multispace.prepare ~check net {profile with multispace=config.multispace} plan with
           | Error info->
             let families=match selected with
               | Auto_strategy.Symmetric_plan(_,_,_,_,symmetry,_)->symmetry.families
               | _->[] in
             (match Monotone_space.prepare ~check ~families ?sum_cap:!working_sum_cap net {profile with multispace=config.multispace} plan with
              | None->report_multispace info;global ()
              | Some monotone->
                let details=Monotone_space.diagnostics monotone in
                report_multispace (`Assoc(["enabled",`Bool true;"reason",`String "certified_monotone_phases"]@details));
                let local_progress ?(details=[]) phase step=progress ~details:(selection @ details) phase step in
                match (try Ok(solve profile ~selection ~progress:local_progress ~population ~monotone Config.Table plan)
                  with Monotone_space.Reject reason->Error reason
                     | Error(Bound_exceeded,_)->Error "phase_domain_exceeded"
                     | Error(Out_of_memory,_) | Out_of_memory->Error "phase_memory_limit") with
                | Ok result->result
                | Error reason->report_multispace (`Assoc(["enabled",`Bool false;"reason",`String reason]@details));
                  Gc.full_major();global ())
           | Ok multispace->
             let variables=Multispace.required_variables multispace in
             let backend=Config.backend (Z.of_int variables) in
             let details=Multispace.diagnostics multispace in
             report_multispace (`Assoc(["enabled",`Bool true;"reason",`String "certified_two_modes"] @ details));
             let local_progress ?(details=[]) phase step=progress ~details:(selection @ details) phase step in
             match (try Ok (solve profile ~selection ~progress:local_progress ~population ~multispace backend plan)
                    with Error(Bound_exceeded,_) -> Error "local_domain_exceeded"
                       | Error(Out_of_memory,_) | Out_of_memory -> Error "local_memory_limit") with
             | Ok result->result
             | Error reason->
               report_multispace (`Assoc(["enabled",`Bool false;"reason",`String reason] @ details));
               Gc.full_major();
               if backend=Config.C68mt then Robdds.C68MT.collect();
               global ()
         end in
       try run () with
       | Bound.Overflow _ when Option.is_some population->
         Gc.full_major();Robdds.C68MT.collect();
         attempt ~allow_population:false floors
       | Bound.Overflow witness->
         let floors=Option.value ~default:(initial_floors net config) floors in
         let pumping=if early_enabled && not !growing_cycle_certified &&
           List.mem config.exam ["CTLCardinality";"CTLFireability"] then
           let places=List.filter_map(fun (v:Bound.violation)->
             if v.certified then None else Some v.place)witness.violations in
           if places=[] then None else
           Explicit.growing_cycle ~check ~deadline:(Unix.gettimeofday()+.min 2. (config.timeout*.0.02))
             net ~event:witness.transition ~places
         else None in
         let coverage=match pumping with
          | Some(prefix,cycle)->
            growing_cycle_certified:=true;
            let events ids=`List(List.map(fun id->`String id)ids) in
            let proof=`Assoc["kind",`String "verified_growing_cycle";
              "prefix",events prefix;"cycle",events cycle] in
            bound_history:=proof::!bound_history;persist_history();
            report ~details:["proof",proof] "properties" (Some "unbounded_ctl_coverability");
            let exception Coverability_budget in
            let until=Unix.gettimeofday()+.min 12. (config.timeout*.0.05) in
            let check_cover ()=check();if Unix.gettimeofday()>=until then raise Coverability_budget in
            (try answer_coverable_reachability (Coverability.analyze ~check:check_cover net)
             with Coverability_budget->None)
          | None->None in
         (match coverage with
          | Some result->result
          | None->match coverability_action floors with
          | Some(`Result result)->result
          | Some(`Retry next)->
            Gc.full_major();Gc.full_major();
            if Lazy.force global_backend=Config.C68mt then Robdds.C68MT.collect();
            attempt(Some next)
          | None->
            let next=expand_bounds profile floors witness in
            Gc.full_major();Gc.full_major();
            if Lazy.force global_backend=Config.C68mt then Robdds.C68MT.collect();
            attempt(Some next))
   in
   (try attempt None with
    | Status.Error(status,message) when !bound_history<>[] ->persist_history();raise(Adaptive_error(status,message,history_json()))
    | Out_of_memory when !bound_history<>[] ->persist_history();raise(Adaptive_error(Out_of_memory,"out of memory after adaptive bound expansion",history_json())))
 end
 in
 let solve_global properties remaining_ids =
   try solve_remaining properties with
   | (Error(Variable_limit,_) | Adaptive_error(Variable_limit,_,_)) as rejected->
     match variable_fallback with
     | None -> raise rejected
     | Some fallback -> fallback remaining_ids rejected in
 match local with
 | Some {input;remaining=(_::_ as remaining);verdicts;component_count;profiles}->
   let remaining_ids=List.map(fun (p:Property.t)->p.id)remaining in
   let result=with_request_properties remaining (fun path->solve_global (Some path) (Some remaining_ids)) in
   let open Yojson.Safe.Util in
   let fields=to_assoc result in
   let answers=Hashtbl.create (List.length input) in
   List.iter(fun (id,value)->Hashtbl.replace answers id value) (member "verdicts" result |> to_assoc);
   List.iter(fun (id,value)->Hashtbl.replace answers id value) verdicts;
   let verdicts_in_order=List.filter_map(fun (p:Property.t)->
     Option.map(fun value->p.id,value)(Hashtbl.find_opt answers p.id))input in
   let summary=match request_plan with Some(`Assoc summary,_)->summary | _->[] in
   let plan=`Assoc(["execution",`String "local_EF_AG_then_global";
      "local_properties",`Int(List.length verdicts);"global_properties",`Int(List.length remaining)]
      @ List.remove_assoc "execution" summary) in
   `Assoc(["verdicts",`Assoc verdicts_in_order;"request_plan",plan;
      "components",`Int component_count;"component_profiles",`List profiles]
      @ List.remove_assoc "verdicts" (List.remove_assoc "request_plan" fields))
 | _->solve_global properties prefiltered_ids
 in
 let witness=match config.exam with
   | "ReachabilityFireability"->Some Property.fireability_witness
   | "ReachabilityCardinality"->Some Property.cardinality_witness
   | ("CTLCardinality"|"CTLFireability") when early_enabled->
     Some(fun f->Option.map(fun (goal,answer,_)->goal,answer)(Early_proofs.target f))
   | _->None in
 match properties,witness with
 | Some input_path,Some witness when not ltl_worker && generic_formula=None && config.bounds="certified"
     && not config.diagnostics && (config.auto_strat || config.strategy<>"explicit")->
   let input=Property.load input_path in
   let validate=Property.validator net in
   List.iter(fun (p:Property.t)->check();validate p.formula)input;
   progress "properties" (Some "initial_reachability_witnesses");
   let answers=Hashtbl.create (List.length input) in
   let publish id answer proof =
     Progress.verdict(id,`Bool answer);
     Hashtbl.add answers id (answer,proof) in
   let is_ctl=List.mem config.exam ["CTLCardinality";"CTLFireability"] in
   if is_ctl then begin
     progress "properties" (Some "ctl_logic");
     let simplify=Property.simplify_ctl ~canonical_fireability:early_enabled ~check Fun.id in
     List.iter(fun (p:Property.t)->match simplify p.formula with
       | Property.True->publish p.id true `Ctl_logic
       | Property.False->publish p.id false `Ctl_logic
       | _->())input
   end else
     initial_reachability_witnesses ~check
       ~timeout:(min 1. (max 0. (start+.config.timeout-.Unix.gettimeofday())*.0.02))
       ~on_result:(fun id answer firing->publish id answer (`Firing firing)) net witness input;
   let pending ()=List.filter(fun (p:Property.t)->not(Hashtbl.mem answers p.id))input in
   let facts=Reachability_feedback.create net in
   List.iter(fun predicate->Reachability_feedback.forbid facts (Property.Neg predicate))seed_predicates;
   List.iter(fun (id,bound)->Reachability_feedback.forbid facts
     (Property.Le(Property.Constant(Z.succ bound),Property.Tokens[id])))seed_bounds;
   let exclude_by_state_equation ~check ~deadline model requests =
     let encode=Property.state_equation_goals ~check model in
     let goals=List.filter_map(fun ((p:Property.t),formula)->
       Option.bind (witness formula)(fun (target,answer)->
         Option.bind (witness p.formula)(fun (original,original_answer)->
           if answer<>original_answer then None else
           Option.map(fun smt->(p.id,original,not answer),smt)(encode target))))requests in
     if goals<>[] then begin
       progress "properties" (Some "property_state_equation");
       let remaining=max 0. (deadline-.Unix.gettimeofday()) in
       State_equation.excluded ~sparse:true ~check ~timeout:(min 6. (remaining*.0.3))
         (Petri.reduction_net model) goals
       |> List.iter(fun (id,target,answer)->
         Reachability_feedback.forbid facts target;
         publish id answer `State_equation)
     end in
   let probe ~check:check_probe ~deadline =
     if early_enabled && config.reduction="structural" then begin
       Option.iter (Reachability_feedback.cap_total facts) (Early_proofs.total_bound ~check:check_probe net);
       exclude_by_state_equation ~check:check_probe ~deadline net
         (List.map(fun (p:Property.t)->p,p.formula)(pending ()))
     end;
     if pending ()<>[] && config.reduction="structural" then begin
       progress "properties" (Some "certified_reachability_bounds");
       let sample_reserve=if early_enabled then 0.4 else 0. in
       let now=Unix.gettimeofday() in
       let deadline=now+.(deadline-.now)*.(1.-.sample_reserve) in
       let check_probe ()=check_probe();if Unix.gettimeofday()>=deadline then raise Early_proofs.Budget in
       let budget=Planner_budget.{started=now;seconds=deadline-.now} in
       try
         let reduction=Reduction.analyze ~check:check_probe
           ~certified_bounds:(Reachability_feedback.certified_bounds facts) net config in
         let simplify=Property.simplify_reachable ~ctl:is_ctl ~certify_monotone:early_enabled ~check:check_probe
           ~additional_sums:(Reachability_feedback.sum_bounds facts) net reduction in
         if early_enabled then begin
           let encode=Property.state_equation_goals ~check:check_probe net in
           let goals=List.filter_map(fun (p:Property.t)->
             Option.bind (witness p.formula)(fun (target,answer)->
               Option.bind (Ltl_structure.affected_places ~check:check_probe net [target])(fun support->
                 if List.length support>256 then None else
                 Option.map(fun smt->(p.id,target,not answer),support,smt)(encode target))))(pending ()) in
           State_equation.exclude_with_invariants ~check:check_probe
             ~timeout:(min 3. (max 0. ((deadline-.Unix.gettimeofday())*.0.20)))
             ~bounds:(Reduction.bounds reduction) ~certified:(Reduction.certified reduction)
             ~sums:(Reachability_feedback.sum_bounds facts @ Reduction.reachable_sums reduction)
             ~weighted_sums:(List.map(fun (sum:Marking_facts.sum)->sum.terms,sum.limit,sum.exact)
               (Reduction.marking_sums reduction)) goals
           |> List.iter(fun (id,target,answer)->
             Reachability_feedback.forbid facts target;publish id answer `Certified_bounds)
         end;
         let transition=Property.transition_lookup net in
         let proved (p:Property.t) target witness_answer answer ~absent =
           if answer<>witness_answer && absent then Reachability_feedback.forbid facts target;
           publish p.id answer `Certified_bounds in
         let tasks=List.filter_map(fun (p:Property.t)->
           check_probe();
           let candidate=witness p.formula in
           match simplify p.formula with
           | (Property.True | Property.False) as value->
             let answer=value=Property.True in
             (match candidate with
              | Some(target,witness_answer)->
                let absent=answer<>witness_answer &&
                  (match Early_proofs.target p.formula with
                   | Some(_,_,true)->simplify target=Property.False
                   | _->true) in
                proved p target witness_answer answer ~absent
              | None->publish p.id answer `Certified_bounds);
             None
           | _->Option.bind candidate (fun (target,witness_answer)->
             Option.map(fun demands->p,target,witness_answer,demands)
               (Reachability_feedback.demands ~multi_place:early_enabled ~check:check_probe ~transition facts target)))(pending ()) in
         if tasks<>[] && config.encoding<>"nupn" then begin
           let initial=Petri.initial net in
           let initialize=Explicit.create_coverability_search ~check:check_probe ~budget net
             ~disabled:(Reduction.disabled_transitions reduction) ~initial
             ~certified:(Reduction.certified reduction) ~bounds:(Reduction.bounds reduction)
             (Reachability_feedback.sum_bounds facts @ Reduction.reachable_sums reduction) in
           let cover=initialize ~cache_terms:16_384 in
           let concrete=Property.concrete_predicate net in
           let rec visit left = function
             | []->()
             | (p,target,witness_answer,demands)::rest->
               check_probe();
               let now=Unix.gettimeofday() in
               let share=now+.(deadline-.now)/.float_of_int left in
               let rec try_demands complete = function
                 | []->if complete then proved p target witness_answer (not witness_answer) ~absent:true
                 | demand::rest->
                   match cover ~deadline:share demand with
                   | Explicit.Uncoverable->try_demands complete rest
                   | Explicit.Incomplete->
                     if Unix.gettimeofday()<share then try_demands false rest
                   | Explicit.Covered path->
                     let marking=Explicit.replay_coverability ~check:check_probe net initial demand path in
                     if not(concrete target marking) then
                       fail Internal_error "coverability witness does not satisfy its property";
                     let firings=List.map(fun event->net.transitions.(event).id)path in
                     let needs_step=match Early_proofs.target p.Property.formula with
                       | Some(_,_,step)->step | None->false in
                     if not needs_step || path<>[] then
                       publish p.Property.id witness_answer (`Coverability firings) in
               try_demands true demands;
               visit (left-1) rest in
           visit (List.length tasks) tasks
         end
       with Early_proofs.Budget | Planner_budget.Exhausted->()
     end;
     if early_enabled && (is_ctl || config.reduction="structural") then begin
       let observe,done_=Early_proofs.observer ~check:check_probe
          ~compile:(Property.concrete_predicate ~check:check_probe net) (pending ())
          ~publish:(fun id answer path->publish id answer (`Walk(List.rev path))) in
       if not(done_()) then begin
         progress "properties" (Some "concrete_property_witnesses");
         Early_proofs.walks ~check:check_probe net
           ~observe:(fun depth marking path->observe depth marking path;
             if done_() then raise Early_proofs.Finished)
           ~deadlock:(fun _->()) ~lasso:(fun _ _ _->())
       end
     end in
   let focused () = if early_enabled && config.exam="ReachabilityFireability" && config.reduction="structural"
      && Array.length net.transitions<=2048 && pending ()<>[] then
     Early_proofs.within ~check ~start config (fun check deadline->
       let queries=pending () in
       let count=List.length queries in
       let observe,done_=Early_proofs.observer ~check
         ~compile:(Property.concrete_predicate ~check net) queries
         ~publish:(fun id answer path->publish id answer (`Walk(List.rev path))) in
       let prefer=Early_proofs.fireability_preference ~check net in
       let exception Slice in
       List.iteri(fun i (p:Property.t)->
         check();
         if not(Hashtbl.mem answers p.id) then Option.iter(fun (goal,_)->
           progress "properties" (Some ("targeted_fireability_witness "^p.id));
           let now=Unix.gettimeofday() in
           let until=now+.(deadline-.now)/.float_of_int (count-i) in
           let check_slice ()=check();if Unix.gettimeofday()>=until then raise Slice in
           try Early_proofs.walks ~check:check_slice ~samples:128 ~seed:(38455+i)
             ~prefer:(prefer goal) net
             ~observe:(fun depth marking path->
               observe depth marking path;
               if done_() then raise Early_proofs.Finished;
               if Hashtbl.mem answers p.id then raise Slice)
             ~deadlock:(fun _->()) ~lasso:(fun _ _ _->())
           with Slice->())(Property.fireability_witness p.formula))queries) in
   let requests (_,rewrite,_) =
     List.map(fun (p:Property.t)->
       {p with formula=rewrite (Reachability_feedback.simplify facts p.formula)})(pending ()) in
   let symmetry ((net,rewrite,_) as problem) =
     let queries=requests problem in
     let predicates=Reachability_feedback.invariants facts rewrite in
     let source_places=Property.place_lookup net in
     let bounds=Reachability_feedback.certified_bounds facts
       |>List.filter(fun (id,_)->try ignore(source_places id);true with Error(Invalid_input,_)->false) in
     let baseline=net,queries,predicates,bounds in
     if not early_enabled || net_override<>None ||
        not(List.mem config.exam ["ReachabilityFireability";"CTLFireability"]) then baseline
     else
       let exception Limit in
       let until=Unix.gettimeofday()+.min 2. (config.timeout*.0.02) in
       let check_local ()=check();if Unix.gettimeofday()>=until then raise Limit in
       try
         with_request_properties queries (fun properties->
           match Auto_strategy.select ~check:check_local ~properties net config with
           | Auto_strategy.Symmetric_plan(_,_,_,_,_,Some quotient)->
             (match Population.map_properties ~check:check_local quotient queries with
              | Some mapped->quotient.net,mapped,
                Population.map_predicates ~check:check_local quotient predicates,
                Population.map_bounds ~check:check_local quotient bounds
              | None->baseline)
           | _->baseline)
       with Limit | Error((Unsupported | Variable_limit),_)->baseline
          | Out_of_memory->Gc.full_major();baseline in
   let split _ (net,queries,predicates,bounds) =
   if early_enabled && net_override=None && pending ()<>[] then begin
     Early_proofs.within ~check ~start config (fun check deadline->
       let analysis=Property_cone.create ~check net in
       let scopes=Hashtbl.create 8 in
       let ordered=ref [] in
       let original=Hashtbl.create (List.length input) in
       List.iter(fun (p:Property.t)->Hashtbl.add original p.id p.formula)input;
       List.iter(fun (p:Property.t)->
         check();
         let formula=Hashtbl.find original p.id in
         match witness p.formula,witness formula with
         | Some(target,answer),Some(original_target,original_answer) when answer=original_answer &&
             (match Early_proofs.target formula,Early_proofs.target p.formula with
              | Some(_,_,true),_ | _,Some(_,_,true)->false | _->true)->
           Option.iter(fun key->
             let peers=match Hashtbl.find_opt scopes key with
               | Some peers->peers
               | None->ordered:=key::!ordered;[] in
             Hashtbl.replace scopes key ((p,original_target,answer)::peers)
           )(Property_cone.support ~check analysis target)
         | _->())queries;
       let details=ref [] in
       let work=List.rev !ordered in
       List.iteri(fun index ((places,events) as key)->
         check();
         let timeout=min 5. (max 0. (deadline-.Unix.gettimeofday())/.float_of_int (List.length work-index)) in
         if timeout>0.05 then begin
           let scope=Property_cone.project analysis key in
           let validate=Property.validator scope and place=Property.place_lookup scope in
           let seed_predicates=List.filter(fun predicate->
             check();try validate predicate;true with Error(Invalid_input,_)->false)predicates in
           let seed_bounds=List.filter(fun (id,_)->
             check();try ignore(place id);true with Error(Invalid_input,_)->false)bounds in
           let requests=List.rev(Hashtbl.find scopes key) in
           let child={config with timeout;requests_ast=false} in
           progress ~details:["places",`Int(List.length places);"transitions",`Int(List.length events)]
             "properties" (Some "closed_property_cone");
           let local=Hashtbl.create (List.length requests) in
           let request_index=Hashtbl.create (List.length requests) in
           List.iter(fun ((p:Property.t),target,answer)->Hashtbl.add request_index p.id (target,answer))requests;
           let remember (id,value)=match Hashtbl.find_opt request_index id,value with
             | Some _,`Bool _->Hashtbl.replace local id value
             | _->() in
           let result=try
             with_request_properties (List.map(fun (p,_,_)->p)requests)(fun properties->
               Progress.with_verdict_observer remember (fun()->
                 Some(run_pt_with_fallback ~properties ~net_override:scope
                   ~seed_predicates ~seed_bounds path child)))
           with Error((Timeout|Unsupported|Out_of_memory|Variable_limit|Bound_exceeded),_)
              | Adaptive_error((Timeout|Unsupported|Out_of_memory|Variable_limit|Bound_exceeded),_,_)->None
              | Out_of_memory->Gc.full_major();None in
           let open Yojson.Safe.Util in
           Option.iter(fun result->List.iter remember (member "verdicts" result |> to_assoc))result;
           let verdicts=List.filter_map(fun ((p:Property.t),target,witness_answer)->
             match Hashtbl.find_opt local p.id with
             | Some(`Bool answer as value)->
               if answer<>witness_answer then Reachability_feedback.forbid facts target;
               publish p.id answer `Cone;
               Some(p.id,value)
             | _->None)requests in
           details:=`Assoc["places",`Int(List.length places);"transitions",`Int(List.length events);
             "verdicts",`Assoc verdicts]::!details;
           Progress.write "property-cones.json" (`List(List.rev !details))
         end)work)
   end in
   let last_reduction=ref (-1) in
   let reduce _ =
     let revision=Hashtbl.length answers in
     if revision= !last_reduction || config.encoding="nupn" then None else begin
       last_reduction:=revision;
       match Reachability_feedback.reduce ~check facts with
       | None->None
       | Some(reduced,rewrite,details)->
         progress ~details "prepare" (Some "reachability_feedback");
         Some(reduced,rewrite,["reachability_feedback",`Assoc details])
     end in
   let prove ~pass (model,rewrite,_) =
     if pass=1 then begin
       if early_enabled && is_ctl && pending ()<>[] then begin
         let now=Unix.gettimeofday() in
         let deadline=now+.min 8. (max 0. (start+.config.timeout-.now)*.0.04) in
         let evidence=ref [] in
         progress "properties" (Some "concrete_ctl_lassos");
         Early_proofs.ctl_lassos ~check ~deadline net (pending ()) (fun id answer proofs->
           if not(Hashtbl.mem answers id) then begin
             let lassos=List.map(fun (firings,loop)->`Assoc["loop",`Int loop;
               "firings",`List(List.map(fun id->`String id)firings)])proofs in
             evidence:=`Assoc["id",`String id;"verdict",`Bool answer;"lassos",`List lassos]::!evidence;
             Progress.write "ctl-lassos.json" (`List(List.rev !evidence));
             publish id answer `Certified_bounds
           end);
         if pending ()<>[] then
           let until=Unix.gettimeofday()+.min 6. (max 0. (start+.config.timeout-.Unix.gettimeofday())*.0.04) in
           (try Pt_observation_symmetry.prove_ctl ~check ~deadline:until net (pending ()) (fun id answer states->
             progress ~details:["orbits",`Int states] "properties" (Some "pt_ctl_symmetry");
             Option.iter (fun (p:Property.t)->match Early_proofs.target p.formula with
               | Some(goal,target_answer,false) when answer<>target_answer->Reachability_feedback.forbid facts goal
               | _->())(List.find_opt(fun (p:Property.t)->p.id=id)input);
             publish id answer `Certified_bounds)
            with Early_proofs.Budget->())
       end;
       Early_proofs.within ~check ~start config (fun check deadline->probe ~check ~deadline);
       focused ();
       if early_enabled && is_ctl && pending ()<>[] then begin
         let now=Unix.gettimeofday() in
         let remaining=max 0. (start+.config.timeout-.now) in
         let deadline=now+.min 5. (remaining*.0.04) in
         let check_prefix ()=check();if Unix.gettimeofday()>=deadline then raise Early_proofs.Budget in
         try
           progress "properties" (Some "concrete_ctl_prefix");
           let decide=Early_proofs.ctl_prefix ~check:check_prefix ~deadline:(now+.(deadline-.now)*.0.4) net in
           List.iter(fun (p:Property.t)->Option.iter(fun answer->
             (match Early_proofs.target p.formula with
              | Some(goal,target_answer,false) when answer<>target_answer->Reachability_feedback.forbid facts goal
              | _->());
             publish p.id answer `Certified_bounds)(decide p.formula))(pending ())
         with Early_proofs.Budget->()
       end
     end else begin
       let simplify (p:Property.t)=rewrite (Reachability_feedback.simplify facts p.formula) in
       List.iter(fun (p:Property.t)->
         match simplify p with
         | Property.True->publish p.id true `Certified_bounds
         | Property.False->publish p.id false `Certified_bounds
         | _->())(pending ());
       if model!=net && pending ()<>[] then
         Early_proofs.within ~check ~start config (fun check deadline->
           exclude_by_state_equation ~check ~deadline model
             (List.map(fun p->p,simplify p)(pending ())))
     end in
   let deadline=Unix.gettimeofday()+.min 90. (config.timeout*.0.15) in
   let reduced_net,rewrite,reduction_details=Property_optimization.run
     ~check ~available:(fun()->Unix.gettimeofday()<deadline) ~pending ~prove ~reduce
     ~symmetry ~split (net,Fun.id,[]) in
   let sum_cap=Reachability_feedback.total_bound facts in
   let certified_predicates=Reachability_feedback.invariants facts rewrite in
   let remaining=List.map(fun (p:Property.t)->
     {p with formula=rewrite (Reachability_feedback.simplify facts p.formula)})(pending ()) in
   let ctl_plan=match ltl_executable with
     | Some _ when early_enabled && is_ctl && remaining<>[]->
       let exception Limit in
       let until=Unix.gettimeofday()+.min 3. (config.timeout*.0.02) in
       let check_local ()=check();if Unix.gettimeofday()>=until then raise Limit in
       (try Population.ctl_plan ~check:check_local ~cardinality:(config.exam="CTLCardinality")
         reduced_net remaining with Limit->[])
     | _->[] in
   let rec temporal_depth = function
     | Property.EX f | AX f | EF f | AF f | EG f | AG f->1+temporal_depth f
     | EU(a,b) | AU(a,b)->1+max (temporal_depth a) (temporal_depth b)
     | Neg f->temporal_depth f
     | And fs | Or fs->List.fold_left(fun depth f->max depth (temporal_depth f))0 fs
     | True | False | Deadlock | Fireable _ | Le _->0 in
   let nested=List.exists(fun (p:Property.t)->temporal_depth p.formula>=3)remaining in
   let isolated=
     if ctl_plan<>[] || (is_ctl && early_enabled && List.length remaining>1 &&
        Option.is_none(Petri.connected_unit_transfers ~check reduced_net) &&
        (nested || not(Property_cone.share_context ~check reduced_net remaining)))
     then ltl_executable else None in
   if Option.is_none isolated && Hashtbl.length answers=0 && reduced_net==net then
     solve ?sum_cap ~certified_predicates net (Reachability_feedback.certified_bounds facts) properties None else
   let witnesses=List.filter_map(fun (p:Property.t)->
     match Hashtbl.find_opt answers p.id with
     | Some(answer,`Firing firing)->
       Some(`Assoc["id",`String p.id;"verdict",`Bool answer;
         "transitions",`List(Option.to_list(Option.map(fun id->`String id)firing))])
     | _->None)input in
   let certified=List.filter_map(fun (p:Property.t)->
     match Hashtbl.find_opt answers p.id with
     | Some(answer,(`Certified_bounds | `State_equation | `Cone | `Ctl_logic))->Some(p.id,`Bool answer)
     | _->None)input in
   let coverability=List.filter_map(fun (p:Property.t)->
     match Hashtbl.find_opt answers p.id with
     | Some(answer,(`Coverability firings | `Walk firings))->
       Some(`Assoc["id",`String p.id;"verdict",`Bool answer;
         "transitions",`List(List.map(fun id->`String id)firings)])
     | _->None)input in
   let fields,computed=match remaining with
     | []->
       let implementation=if coverability<>[] then "reachability_coverability_witnesses"
         else if certified=[] then "initial_reachability_witnesses"
         else "certified_reachability_bounds" in
       ["implementation",`String implementation;
        "states",`Null;"deadlocks",`Null;"nodes",`Null;"trace",`Null;
        "variables",`Int 0;"reachability_complete",`Bool false;
        "counting",`Null;"native_stats",`Null;"native_peak_bytes",`Null;
        "timings",`Assoc["parse",`Float(parsed-.start);
          "prepare",`Float 0.;"solve",`Float 0.;
          "properties",`Float(Unix.gettimeofday()-.parsed);"count_exact",`Float 0.]], []
     | _->
       let ids=List.map(fun (p:Property.t)->p.id)remaining in
       let bounds=Reachability_feedback.certified_bounds facts in
       let result=match isolated with
         | Some executable->
           isolated_ltl ~executable ~check ~start ~guard_seeds:[]
             ~progress:(fun ~details phase step->progress ~details phase step)
             ~certified_predicates ~certified_bounds:bounds ?variable_fallback ~ctl_plan config reduced_net remaining []
         | None->
           with_request_properties remaining(fun path->
             solve ?sum_cap ~certified_predicates reduced_net bounds (Some path) (Some ids)) in
       let open Yojson.Safe.Util in
       List.remove_assoc "verdicts" (to_assoc result), member "verdicts" result |> to_assoc in
   let verdicts=List.filter_map(fun (p:Property.t)->
     match Hashtbl.find_opt answers p.id with
     | Some(answer,_)->Some(p.id,`Bool answer)
     | None->Option.map(fun value->p.id,value)(List.assoc_opt p.id computed))input in
   let fields=match List.assoc_opt "proof" fields with
     | Some(`Assoc proof) when List.assoc_opt "kind" proof=Some(`String "verified_fireability_witnesses")->
       let open Yojson.Safe.Util in
       let later=List.assoc "witnesses" proof |> to_list in
       let all=List.map(fun evidence->member "id" evidence |> to_string,evidence)(witnesses @ later) in
       let ordered=List.filter_map(fun (p:Property.t)->List.assoc_opt p.id all)input in
       let proof=`Assoc(("witnesses",`List ordered)::List.remove_assoc "witnesses" proof) in
       ("proof",proof)::List.remove_assoc "proof" fields
     | _->fields in
   let certified=if certified=[] then [] else ["certified_verdicts",`Assoc certified] in
   let coverability=if coverability=[] then [] else ["coverability_witnesses",`List coverability] in
   let state_equation=List.filter_map(fun (p:Property.t)->
     match Hashtbl.find_opt answers p.id with
     | Some(answer,`State_equation)->Some(p.id,`Bool answer)
     | _->None)input in
   let equation_details=if state_equation=[] then [] else ["state_equation_verdicts",`Assoc state_equation] in
   let ctl_logic=List.filter_map(fun (p:Property.t)->
     match Hashtbl.find_opt answers p.id with
     | Some(answer,`Ctl_logic)->Some(p.id,`Bool answer)
     | _->None)input in
   let logic_details=if ctl_logic=[] then [] else ["ctl_logic_verdicts",`Assoc ctl_logic] in
   `Assoc(["verdicts",`Assoc verdicts;"initial_witnesses",`List witnesses]
     @ certified @ coverability @ equation_details @ logic_details @ reduction_details @ fields)
 | _ when early_enabled && not ltl_worker && List.mem config.exam ["LTLCardinality";"LTLFireability"] ->
   let path=match properties with Some path->path | None->fail Invalid_input "--properties is required" in
   let input=Property.load_ltl path in
   let expected=List.length input and evidence=ref [] in
   let witness_events=Hashtbl.create 16 in
   let remember path=List.iter(fun id->Hashtbl.replace witness_events id ())path in
   let publish id answer details =
     let verdict=id,`Bool answer in
     Progress.verdict verdict;
     early_ltl:=verdict::!early_ltl;
     evidence:=`Assoc(("id",`String id)::details)::!evidence in
   progress "properties" (Some "concrete_ltl_lassos");
   (try Early_proofs.within ~check ~start config (fun check deadline->
     let structure=Ltl_structure.analyze ~check net in
     let now=Unix.gettimeofday() in
     let witness_deadline=now+.(deadline-.now)*.0.8 in
     let check_witness ()=check();if Unix.gettimeofday()>=witness_deadline then raise Early_proofs.Budget in
     (try Early_proofs.ltl ~check:check_witness ~deadline:witness_deadline ~structure net config path
        ~on_input:ignore
        ~publish_prefix:(fun id path->remember path;publish id false ["kind",`String "concrete_prefix";
          "transitions",`List(List.map(fun id->`String id)path)])
        ~publish_absorbing:(fun id path->remember path;publish id false ["kind",`String "absorbing_observations";
          "transitions",`List(List.map(fun id->`String id)path)])
        (fun id answer witness->
          let details=match witness with
            | None->["kind",`String "certified_ltl_predicate"]
            | Some(path,loop)->remember path;["kind",`String "concrete_lasso";
                "transitions",`List(List.map(fun id->`String id)path);"loop",`Int loop] in
          publish id answer details)
      with Early_proofs.Budget | Early_proofs.Finished | Planner_budget.Exhausted->());
     if expected<>List.length !early_ltl then
       Ltl.prove_projections ~check ~deadline ~structure ~progress:(fun phase step->progress phase step)
         ~skip:(List.map fst !early_ltl) net config path
         (fun id states->publish id true ["kind",`String "ltl_projection";"states",`Int states]))
    with Error(Unsupported,_)->());
   if expected<>List.length !early_ltl then
     Early_proofs.within ~check ~start config (fun check deadline->
       try Ltl.prove_symmetry ~check ~deadline ~progress:(fun phase step->progress phase step)
         ~skip:(List.map fst !early_ltl) net config path
         (fun id answer states->publish id answer ["kind",`String "ltl_symmetry_quotient";"states",`Int states])
       with Error(Unsupported,_)->());
   if !evidence<>[] then Progress.write "early-ltl-witnesses.json" (`List(List.rev !evidence));
   if expected=List.length !early_ltl then
     `Assoc["implementation",`String "early_ltl_proofs";
       "states",`Null;"deadlocks",`Null;"nodes",`Null;"trace",`Null;"variables",`Int 0;
       "reachability_complete",`Bool false;"verdicts",`Assoc(List.rev !early_ltl)]
   else (match ltl_executable with
     | Some executable->
       let guard_seeds=Array.fold_left(fun acc (tr:Petri.transition)->
         if Hashtbl.mem witness_events tr.id then
           List.fold_left(fun acc (p,_)->p::acc)acc tr.delta else acc)[] net.transitions
         |>List.sort_uniq Int.compare in
       isolated_ltl ~executable ~check ~start ~guard_seeds
         ~progress:(fun ~details phase step->progress ~details phase step) config net input !early_ltl
     | None->
       let certified_predicates=List.filter_map(fun (p:Property.t)->
         match p.formula,List.assoc_opt p.id !early_ltl with
         | Property.AG condition,Some(`Bool true) when Property.marking_predicate condition->Some condition
         | _->None)input in
       solve ~certified_predicates net [] properties None)
 | _ when ltl_worker->solve ~certified_predicates:ltl_invariants net ltl_bounds properties None
 | _ when early_enabled && List.mem config.exam ["Liveness";"QuasiLiveness"] ->
   let result=ref None in
   progress "properties" (Some "concrete_liveness_witnesses");
   Early_proofs.within ~check ~start config (fun check deadline->
     Early_proofs.global_exam ~check ~deadline net config generic_formula
       (fun answer kind evidence->
         let verdict=config.exam,`Bool answer in
         Progress.verdict verdict;
         result:=Some(`Assoc["implementation",`String kind;
           "states",`Null;"deadlocks",`Null;"nodes",`Null;"trace",`Null;"variables",`Int 0;
           "reachability_complete",`Bool false;"verdicts",`Assoc[verdict];
           "proof",`Assoc(("kind",`String kind)::evidence)])));
   (match !result with Some result->result | None->solve net [] properties None)
 | _ when early_enabled && config.exam="StateSpace"->
   let metrics=Hashtbl.create 2 and bounds=Hashtbl.create (Array.length net.places) in
   let certified_total=ref seed_total in
   let witnesses=ref [] in
   let tighten place cap=
     let cap=Option.fold ~none:cap ~some:(Z.min cap)(Hashtbl.find_opt bounds place) in
     Hashtbl.replace bounds place cap in
   let cap_total total=
     certified_total:=Some(Option.fold ~none:total ~some:(Z.min total)!certified_total);
     Array.iter(fun(p:Petri.place)->tighten p.id total)net.places in
   List.iter(fun(p,cap)->tighten p cap)seed_bounds;
   Option.iter cap_total seed_total;
   progress "properties" (Some "certified_state_space_maxima");
   Early_proofs.within ~check ~start config (fun check deadline->
     Early_proofs.state_space ~check ~deadline net config
       ~on_total:cap_total
       ~on_bounds:(List.iter(fun(p,cap)->tighten p cap))
       ~on_witness:(record_state_space_witness net witnesses)
       (fun key value->
         if key="max_token_in_place" then
           Array.iter(fun(p:Petri.place)->tighten p.id value)net.places;
         if key="max_token_per_marking" then cap_total value;
         Progress.exact_metric key (`String(Z.to_string value));Hashtbl.replace metrics key value));
   let phase=ref None in
   if net_override=None && config.requests_ast && config.reduction="structural" then
     Early_proofs.within ~check ~start config (fun check _->
       phase:=Early_proofs.initial_phase ~check net);
   let from_after=match !phase with
     | None->None
     | Some phase->
       let initial=Petri.initial net in
       let max_place=Array.fold_left Z.max Z.zero initial
       and total=Array.fold_left Z.add Z.zero initial in
       let transform key = function
         | `String n as value->
           let exactly f=`String(Z.to_string(f(Z.of_string n))) in
           (match key with
            | "states" | "transitions"->exactly Z.succ
            | "max_token_in_place"->exactly (Z.max max_place)
            | "max_token_per_marking"->exactly (Z.max total)
            | _->value)
         | value->value in
       let proof=["entry_transition",`String phase.entry;"separator",`String phase.separator] in
       progress ~details:proof "prepare" (Some "state_space_initial_phase");
       Progress.write "state-space-phase.json" (`Assoc proof);
       try
         let result=Progress.with_metric_transform transform (fun()->
           run_pt_with_fallback ~start ~net_override:phase.after
             ~seed_bounds:(Hashtbl.to_seq bounds |>List.of_seq) ?seed_total:!certified_total path config) in
         (match result with
          | `Assoc fields->
            let fields=List.map(fun (key,value)->key,transform key value)fields in
            Some(`Assoc(("initial_phase",`Assoc proof)::fields))
          | _->None)
       with Error((Unsupported | Variable_limit),_) | Adaptive_error((Unsupported | Variable_limit),_,_)->None in
   let result=match from_after with Some result->result | None->
     solve ?sum_cap:!certified_total ~state_space_metrics:(Hashtbl.to_seq metrics |> List.of_seq)
       ~state_space_evidence:!witnesses net (Hashtbl.to_seq bounds |> List.of_seq) properties None in
   (match result with
    | `Assoc fields->
      `Assoc(Hashtbl.fold(fun key value fields->
        let value=`String(Z.to_string value) in
        match List.assoc_opt key fields with
        | None | Some `Null->(key,value)::List.remove_assoc key fields
        | Some exact when exact=value->fields
        | Some _->fail Internal_error ("conflicting exact measures for "^key))metrics fields)
    | result->result)
 | _->solve net [] properties None

let run_ltl_job job =
 let open Yojson.Safe.Util in
 let job=Yojson.Safe.from_file job in
 let id=member "id" job |> to_string and generation=member "generation" job |> to_int in
 let option_value = function
   | `String v->v | `Int v->string_of_int v | `Bool v->string_of_bool v
   | `Float v->Printf.sprintf "%.17g" v
   | _->fail Invalid_input "invalid isolated LTL option" in
 let config=List.fold_left(fun config (key,value)->Config.apply config key (option_value value))
   Config.defaults (member "config" job |> to_assoc) in
 if not(List.mem config.exam ["LTLCardinality";"LTLFireability";"CTLCardinality";"CTLFireability"]) then
   fail Invalid_input "isolated worker requires a temporal examination";
 let model=member "model" job |> to_string and properties=member "properties" job |> to_string in
 let ltl_invariants=Property.load_ltl (member "invariants" job |> to_string)
   |> List.map(fun (p:Property.t)->p.formula) in
 let ltl_bounds=member "bounds" job |> to_assoc
   |> List.map(fun (id,n)->id,Z.of_string(to_string n)) in
 Progress.start_answers [];
 let cooperative_ctl=member "cooperative_ctl" job=`Bool true in
 let result=run_pt_with_fallback ~ltl_worker:true ~cooperative_ctl ~ltl_invariants ~ltl_bounds ~properties model config in
 Progress.complete_answers result;
 `Assoc["id",`String id;"generation",`Int generation;"status",`String "SOLVED";"result",result]

let run_pt ?properties ?generic_formula ?parse_step ?start path config =
 run_pt_with_fallback ?properties ?generic_formula ?parse_step ?start path config

let colored_upper_bounds ?native_unfolder ~start ~check ~properties path (config:Config.t) =
 let progress=Progress.create ~started:start () in
 let known=ref [] in
 let record id maximum =
   known:=(id,maximum)::List.remove_assoc id !known;
   Progress.verdict (id,`String(Z.to_string maximum)) in
 let report_fallback reason =
   let details=["colored_fallback",`String reason;"certified_bounds",`Int(List.length !known)] in
   Progress.write "colored-fallback.json" (`Assoc details);
   progress ~details "prepare" (Some "colored_fallback") in
 let run_unfold ~factor_reads =
   check();
   let remaining={config with timeout=config.timeout-.(Unix.gettimeofday()-.start)} in
   let empty_places=if !known=[] then [] else
     Property.bounds properties |> List.concat_map(fun (id,places)->
       if List.assoc_opt id !known=Some Z.zero then places else []) |> List.sort_uniq String.compare in
   Import.with_pt ?native_unfolder ~factor_reads ~empty_places path (Some properties) remaining
     (fun model properties generic_formula->
       let solve properties=run_pt ?properties ?generic_formula ~parse_step:"converted_pnml" ~start model config in
       if !known=[] then solve properties else
       let queries=Property.bounds (Option.get properties) in
       let pending=List.filter(fun (id,_)->not(List.mem_assoc id !known))queries in
       let filtered=Filename.temp_file "mcc-remaining-bounds" ".xml" in
       Fun.protect ~finally:(fun()->Sys.remove filtered)(fun()->
         Out_channel.with_open_text filtered (fun output->
           output_string output "<property-set>";
           List.iter(fun (id,places)->
             Printf.fprintf output "<property><id>%s</id><formula><place-bound>" (xml_escape id);
             List.iter(fun id->Printf.fprintf output "<place>%s</place>" (xml_escape id))places;
             output_string output "</place-bound></formula></property>")pending;
           output_string output "</property-set>");
         let result=if pending=[] then Colored_input.property_result ~start "colored_upper_bound_witnesses" []
           else solve (Some filtered) in
         match result with
         | `Assoc fields->
           let verdicts=match List.assoc "verdicts" fields with `Assoc values->values | _->assert false in
           let merged=List.map(fun (id,_)->id,match List.assoc_opt id !known with
             | Some n->`String(Z.to_string n) | None->List.assoc id verdicts)queries in
           `Assoc(("verdicts",`Assoc merged)::List.remove_assoc "verdicts" fields)
         | _->result)) in
 let parametric () =
   let deadline=Unix.gettimeofday()+.min 120. (config.timeout*.0.25) in
   let check_parametric () =
     check();
     if config.colored_engine="auto" && Unix.gettimeofday()>=deadline then
       raise Colored_parametric_symbolic.Budget in
   let original=Colored_input.load ~check:check_parametric path in
   let lookup=Colored_input.place_lookup original in
   let queries=Property.bounds properties |> List.map(fun (id,places)->id,List.map lookup places) in
   let plan=Colored_pnml.Parametric.unfold ~check:check_parametric ~factor_reads:true original in
   let model=plan.model in
   let aggregate=try Colored_input.aggregate ~check:check_parametric model (Colored_pnml.Simulation.initial model)
     with Colored_input.Probe_expired ->
       raise(Colored_parametric_symbolic.Unsupported "binding-dependent aggregate arc weights") in
   let memory=Config.memory_bytes config.memory / 4 * 3 in
   let report ~details step=
     let details=("factorized_templates",`Int(List.length plan.factors))::details in
     Progress.write "colored-parametric.json" (`Assoc(("step",`String step)::details));
     progress ~details "solve" (Some step) in
   let admit ~bits ~partitions =
     if config.colored_engine="auto" then begin
       let capacity=Config.variable_capacity Config.C68mt in
       let places=Array.fold_left(fun n (place:Colored_pnml.Model.place)->
         Z.add n (Z.of_int place.sort.size))Z.zero model.places in
       let enough_memory=Config.memory_bytes config.memory>=Config.memory_bytes "12GiB" in
       (* Small P/T layouts are candidates for the native backend. Keep the
          compact colored path for tiny plans and tighter memory budgets. *)
       if enough_memory && bits>capacity/4 && Z.gt partitions (Z.of_int 64)
          && Z.leq places (Z.of_int capacity) then
         raise(Colored_parametric_symbolic.Unsupported "small P/T footprint favors factored unfolding")
     end in
   let values,details=Colored_parametric_symbolic.solve ~admit ~check:check_parametric ~memory ~progress:report
     ~on_bound:record ~known:!known model aggregate queries in
   let verdicts=List.map(fun (id,_)->id,`String(Z.to_string(List.assoc id values)))queries in
   match Colored_input.property_result ~start "colored_parametric_robdd" verdicts with
   | `Assoc fields->`Assoc(("colored_plan",`Assoc details)::fields)
   | result->result in
 match config.colored_engine with
 | "unfold" -> run_unfold ~factor_reads:false
 | "factored-unfold" -> run_unfold ~factor_reads:true
 | "parametric" ->
   (try parametric () with Colored_parametric_symbolic.Unsupported message->fail Unsupported message)
 | _ ->
   progress "properties" (Some "colored_upper_bound_witnesses");
   match Colored_input.upper_bounds ~on_answer:record ~start ~check ~properties path config with
   | Some result->result
   | None->
     let orbit_bounds =
       try
         let model=Colored_input.load ~check path in
         let queries=Property.bounds properties in
         let open_queries=List.filter(fun (id,_)->not(List.mem_assoc id !known))queries in
         if open_queries=[] then None else
         let now=Unix.gettimeofday() in
         let deadline=now+.min 40. (max 0. (start+.config.timeout-.now)*.0.08) in
         let report ~details step=
           Progress.write "colored-orbits.json" (`Assoc(("step",`String step)::details));
           progress ~details "properties" (Some("colored_orbits_"^step)) in
         Option.map(fun maxima->
           List.iter(fun (id,value)->record id value)maxima;
           let verdicts=List.map(fun (id,_)->id,`String(Z.to_string(List.assoc id !known)))queries in
           Colored_input.property_result ~start "colored_permutation_quotient" verdicts)
           (Colored_orbits.upper_bounds ~check ~deadline ~progress:report model open_queries)
       with Colored_pnml.Model.Unsupported _ | Error(Unsupported,_)->None in
     match orbit_bounds with
     | Some result->result
     | None->
     try parametric () with
     | (Colored_parametric_symbolic.Unsupported _ | Colored_pnml.Model.Unsupported _
        | Colored_parametric_symbolic.Budget | Out_of_memory) as failure ->
       let reason=match failure with
         | Colored_parametric_symbolic.Unsupported message | Colored_pnml.Model.Unsupported message->message
         | Colored_parametric_symbolic.Budget->"parametric time budget"
         | Out_of_memory->"parametric memory budget"
         | _->assert false in
       Gc.full_major();
       report_fallback reason;
       match run_unfold ~factor_reads:true with
       | `Assoc fields->`Assoc(("colored_fallback",`String reason)::fields)
       | result->result

let colored_symbolic_liveness ~start ~parsed ~check
    ~(progress : ?details:(string * Yojson.Safe.t) list -> string -> string option -> unit)
    (config:Config.t) model =
 let deadline=Unix.gettimeofday()+.min 120. (config.timeout*.0.25) in
 let check_probe () =
   check();
   if Unix.gettimeofday()>=deadline then raise Colored_parametric_symbolic.Budget in
 let memory=Config.memory_bytes config.memory / 4 * 3 in
 let selection=["implementation",`String "colored_parametric_robdd";
   "reason",`String "colored_parametric_liveness"] in
 try
   let initial=Colored_pnml.Simulation.initial model in
   let aggregate=Colored_input.aggregate ~check:check_probe model initial in
   let report ~details step=progress ~details "solve" (Some step) in
   let non_live,details=Colored_parametric_symbolic.liveness ~check:check_probe
     ~memory ~progress:report model aggregate in
   let verdict="Liveness",`Bool(Option.is_none non_live) in
   let proof=`Assoc["kind",`String "colored_template_reachable_preimages";
     "non_live_transition",Option.fold ~none:`Null ~some:(fun id->`String id)non_live] in
   Progress.verdict verdict;
   Progress.write "auto-strategy-history.json" (`List[`Assoc(selection @ details)]);
   progress ~details:["proof",proof] "properties" (Some "colored_parametric_liveness_complete");
   Some(`Assoc(selection @ details @ [
     "auto_strategy",`Assoc(selection @ details);"proof",proof;
     "states",`Null;"deadlocks",`Null;"nodes",`Null;"trace",`Null;
     "reachability_complete",`Bool true;"verdicts",`Assoc[verdict];
     "timings",`Assoc["parse",`Float(parsed-.start);
       "solve",`Float(Unix.gettimeofday()-.parsed);"count_exact",`Float 0.]]))
 with (Colored_parametric_symbolic.Unsupported _ | Colored_pnml.Model.Unsupported _
      | Colored_input.Probe_expired | Colored_parametric_symbolic.Budget
      | Out_of_memory) as failure ->
   let reason=match failure with
     | Colored_parametric_symbolic.Unsupported message | Colored_pnml.Model.Unsupported message->message
     | Colored_input.Probe_expired->"binding-dependent aggregate arc weights"
     | Colored_parametric_symbolic.Budget->"parametric time budget"
     | Out_of_memory->"parametric memory budget"
     | _->assert false in
   Gc.full_major();
   Progress.write "auto-strategy-history.json"
     (`List[`Assoc(selection @ ["fallback",`String reason])]);
   None

let run ?native_unfolder ?properties path config =
 let start=Unix.gettimeofday() in
 let colored_liveness=if config.Config.auto_strat && config.exam="Liveness"
      && config.bounds="certified" && not config.diagnostics then begin
   let progress=Progress.create ~started:start () in
   let check()=if Unix.gettimeofday()-.start>config.Config.timeout then
       fail Timeout "solver wall time exceeded" in
   try
     progress "prepare" (Some "colored_symmetry_detection");
     let model=Colored_input.load ~check path in
     let parsed=Unix.gettimeofday() in
     let proof=match Colored_resource_liveness.prove_reset_pairs ~check
         ~timeout:(min 2. (config.timeout*.0.05)) model with
       | Some _ as proof->proof
       | None->Colored_resource_liveness.prove ~check model in
     match proof with
     | None->
       let region_deadline=Unix.gettimeofday()+.min 3. (config.timeout*.0.025) in
       (match Colored_optimization.liveness_region ~check ~deadline:region_deadline model with
       | Some proof->
         let verdict="Liveness",`Bool false in
         Progress.verdict verdict;
         progress ~details:["proof",proof] "properties" (Some "colored_closed_liveness_region");
         let open Yojson.Safe.Util in
         let result=Colored_input.property_result ~start "colored_closed_liveness_region" [verdict] in
         Some(`Assoc(("proof",proof)::List.remove_assoc "proof" (to_assoc result)))
       | None->
       let deadline=Unix.gettimeofday()+.min 120. (config.timeout*.0.25) in
       let check_quotient () =
         check();
         if Unix.gettimeofday()>=deadline then raise Colored_parametric_symbolic.Budget in
       let quotient=try Colored_liveness.solve ~start ~parsed ~check:check_quotient ~progress
           ~memory_bytes:(Config.memory_bytes config.memory) model
         with Colored_parametric_symbolic.Budget->None
           | Out_of_memory->Gc.full_major();None in
       (match quotient with Some _ as result->result
        | None->
          match colored_symbolic_liveness ~start ~parsed ~check ~progress config model with
          | Some _ as result->result
          | None->
            let exact=Colored_optimization.exact_graph ~check ~count:false
              ~deadline:(Unix.gettimeofday()+.min 12. (config.timeout*.0.05)) model in
            Option.map(fun answer->
              let verdict="Liveness",`Bool answer in
              Progress.verdict verdict;
              Colored_input.property_result ~start "colored_closed_liveness_graph" [verdict])
              (Option.bind exact (fun graph->graph.Colored_optimization.liveness))))
     | Some proof->
       let verdict="Liveness",`Bool true in
       Progress.verdict verdict;
       progress ~details:["proof",proof] "properties" (Some "colored_resource_liveness");
       Some(`Assoc["implementation",`String "colored_resource_liveness";"proof",proof;
         "states",`Null;"deadlocks",`Null;"nodes",`Null;"trace",`Null;
         "variables",`Int 0;"reachability_complete",`Bool false;"verdicts",`Assoc[verdict];
         "timings",`Assoc["parse",`Float(parsed-.start);
           "properties",`Float(Unix.gettimeofday()-.parsed)]])
   with
   | Colored_pnml.Model.Unsupported _
   | Error((Unsupported | Invalid_input),_)->None
 end else None in
 match colored_liveness with
 | Some result->result
 | None->
 let checked_colored_ctl=
   let exception Expired in
   let deadline=Unix.gettimeofday()+.min 180. (config.Config.timeout*.0.1) in
   let check ()=
     let now=Unix.gettimeofday() in
     if now>=start+.config.timeout then fail Timeout "solver wall time exceeded";
     if now>=deadline then raise Expired in
   let progress=Progress.create ~started:start () in
   let report status fields=
     let fields=("status",`String status)::fields in
     Progress.write "paired-colored-ctl-certificate.json" (`Assoc fields);
     progress ~details:fields "prepare" (Some "verify_paired_colored_unfolding") in
   try prepare_checked_colored_ctl ~check ~report path properties config
   with Expired->report "budget" [];None in
 match checked_colored_ctl with
 | Some(plan,queries)->
   Gc.full_major();
   let check ()=if Unix.gettimeofday()>=start+.config.timeout then fail Timeout "solver wall time exceeded" in
   Colored_solve.run_unfolded_ctl ~start ~check config plan queries
 | None->
 let paired_colored =
   if config.Config.auto_strat && not(List.mem config.exam ["StateSpace";"CTLFireability"])
      && Colored_solve.eligible config then
     match paired_colored_model path,properties with
     | Some model,Some properties->
       Option.bind (replace_pt_variant properties) (fun colored_properties->
         if Sys.file_exists colored_properties then Some(model,Some colored_properties) else None)
     | _->None
   else None in
 match paired_colored with
 | Some(model,colored_properties)->
   let check()=if Unix.gettimeofday()-.start>config.Config.timeout then fail Timeout "solver wall time exceeded" in
   let colored_fallback remaining_ids rejected =
     let equivalence=if config.exam="StateSpace" then catalogue_equivalence path model else None in
     if config.exam="StateSpace" && Option.is_none equivalence then raise rejected;
     let progress=Progress.create ~started:start () in
     let details=match equivalence with None->[] | Some proof->["conversion",proof] in
     progress ~details "parse" (Some "paired_colored_model");
     check();
     let parsed=Unix.gettimeofday() in
     progress ~details "prepare" (Some "colored_slot_projection");
     let result=match Colored_slots.compile ~check model with
     | Some plan->
       let solve properties=Colored_solve.run ~start ~parsed ~check ?properties config plan in
       (match remaining_ids,colored_properties with
        | Some ids,Some path->
          let formulas=Property.load path |> List.filter(fun (p:Property.t)->List.mem p.id ids) in
          if List.length formulas<>List.length ids then raise rejected;
          with_request_properties formulas (fun path->solve (Some path))
        | _->solve colored_properties)
     | None when config.exam="StateSpace"->
       (match Colored_input.direct ~check model config with
        | Some plan->Colored_input.run_direct ~start ~check config plan
        | None->raise rejected)
     | None->raise rejected in
     match equivalence,result with
     | Some proof,`Assoc fields->`Assoc(("conversion",proof)::fields)
     | _->result in
   run_pt_with_fallback ?properties ~start ?ltl_executable:native_unfolder ~variable_fallback:colored_fallback path config
 | None->
 try run_pt_with_fallback ?properties ~start ?ltl_executable:native_unfolder path config with
 | Error(Unsupported,message) when String.starts_with ~prefix:"colored or unknown net type" message ->
   let parsed=Unix.gettimeofday() in
   let check ()=if Unix.gettimeofday()-.start>config.Config.timeout then fail Timeout "solver wall time exceeded" in
   if config.exam="UpperBounds" && (config.colored_engine<>"auto" ||
       (config.auto_strat && config.bounds="certified" && not config.diagnostics)) then
     colored_upper_bounds ?native_unfolder ~start ~check
       ~properties:(match properties with Some path->path | None->fail Invalid_input "--properties is required")
       path config
   else
   match if initial_onesafe_eligible config then Colored_input.initial_unsafe_place ~check path else None with
   | Some witness->
     let parsed=Unix.gettimeofday() in
     let progress=Progress.create ~started:start () in
     initial_unsafe_result ~start ~parsed ~check ~progress config witness
   | None->
   let progress=Progress.create ~started:start () in
   let optimized=
     if config.auto_strat && config.bounds="certified" && not config.diagnostics
        && List.mem config.exam ["ReachabilityCardinality";"ReachabilityFireability";"CTLCardinality";"CTLFireability"] then
       Option.bind properties (fun properties->
         let model=try Some(Colored_input.load ~check path) with
           | Colored_pnml.Model.Unsupported _ | Status.Error((Unsupported|Invalid_input),_)->None in
         Option.map(fun (model:Colored_pnml.Model.t)->
           let queries=Property.load properties in
           let identifiers=Petri.{
             places=Array.map(fun (p:Colored_pnml.Model.place)->{id=p.id;initial=Z.zero})model.places;
             transitions=Array.map(fun (e:Colored_pnml.Model.event)->Arcs.transition e.id [] [])model.events;
             metadata=[]} in
           let validate=Property.validator identifiers in
           List.iter(fun (p:Property.t)->check();validate p.formula)queries;
           let reserve=max 0. (start+.config.timeout-.Unix.gettimeofday())*.0.10 in
           let deadline=Unix.gettimeofday()+.min 45. reserve in
           let prove model queries ~on_answer ~on_absence ~on_witness =
             match config.exam with
             | "ReachabilityCardinality"->
               progress "properties" (Some "colored_cardinality_state_equation");
               ignore(Colored_input.cardinality ~on_answer ~on_absence ~on_witness ~start ~check ~queries model config)
             | "ReachabilityFireability"->
               progress "properties" (Some "colored_fireability_witnesses");
               ignore(Colored_input.fireability ~on_answer ~on_witness ~start ~check ~queries model config)
             | "CTLCardinality" | "CTLFireability"->
               let now=Unix.gettimeofday() in
               let until=min deadline (now+.min 18. (max 0. (start+.config.timeout-.now)*.0.06)) in
               progress "properties" (Some "colored_ctl_quotient");
               Colored_ctl_symmetry.prove ~check ~deadline:until model queries (fun id answer states->
                 progress ~details:["orbits",`Int states;"verdict",`Bool answer] "properties" (Some id);
                 on_answer id (`Bool answer))
             | _->() in
           let result=Colored_optimization.run ~check
             ~available:(fun()->Unix.gettimeofday()<deadline) ~deadline
             ~structural:(config.reduction="structural") ~progress ~prove model queries in
           queries,result)model)
     else None in
   let solve ?(dead_events=[]) ?(empty_places=[]) properties =
     let dead_events=
       if optimized=None && config.auto_strat && config.reduction="structural"
          && List.mem config.exam ["StateSpace";"ReachabilityDeadlock";"StableMarking";"LTLCardinality";"OneSafe"] then
         let additional=try
           let model=Colored_input.load ~check path in
           Colored_optimization.aggregate_dead_events ~check
             ~deadline:(Unix.gettimeofday()+.min 2. (config.timeout*.0.02)) model
         with Colored_pnml.Model.Unsupported _ | Status.Error(Unsupported,_)->[] in
         if additional<>[] then progress ~details:["disabled_transitions",`Int(List.length additional)]
           "prepare" (Some "colored_aggregate_guards");
         List.sort_uniq String.compare (dead_events@additional)
       else dead_events in
     if config.auto_strat && config.exam="StateSpace" && config.bounds="certified" && not config.diagnostics then begin
       progress "properties" (Some "colored_state_space_maxima");
       (try
          let model=Colored_input.load ~check path in
          let now=Unix.gettimeofday() in
          Colored_input.state_space_maxima ~check
            ~deadline:(now+.min 8. (max 0. (start+.config.timeout-.now)*.0.04))
            ~publish:(fun key value->Progress.exact_metric key (`String(Z.to_string value))) config model
        with Colored_pnml.Model.Unsupported _ | Status.Error(Unsupported,_)->())
     end;
     let slots=if config.auto_strat && config.exam<>"StateSpace" && Colored_solve.eligible config then begin
       progress "prepare" (Some "colored_slot_projection");
       Colored_slots.compile ~check path
     end else None in
     match slots with
     | Some plan->
       let plan=Colored_slots.without_events plan (fun id->List.mem id dead_events) in
       Colored_solve.run ~start ~parsed ~check ?properties config plan
     | None->
       match Colored_input.direct ~check path config with
       | Some plan->Colored_input.run_direct ~start ~check config plan
       | None->
         let exact=if config.auto_strat && config.exam="StateSpace" && config.bounds="certified"
           && not config.diagnostics && config.strategy<>"explicit" && config.multispace<>"force" then
           try
             let model=Colored_input.load ~check path in
             Colored_optimization.exact_graph ~check ~count:true
               ~deadline:(Unix.gettimeofday()+.min 12. (config.timeout*.0.05)) model
           with Colored_pnml.Model.Unsupported _ | Status.Error(Unsupported,_)->None
           else None in
         match exact with
         | Some graph->
           let text value=`String(Z.to_string value) in
           let metrics=["states",text graph.states;"transitions",text graph.transitions;"deadlocks",text graph.deadlocks;
             "max_token_in_place",text graph.maximum;"max_token_per_marking",text graph.maximum_sum] in
           List.iter(fun (key,value)->Progress.exact_metric key value)metrics;
           `Assoc(["implementation",`String "colored_weighted_orbit_graph";
             "reachability_complete",`Bool true;"verdicts",`Assoc[];
             "proof",`Assoc["kind",`String "complete_weighted_graph";"orbits",`Int graph.orbits]]
             @ metrics)
         | None->Import.with_pt ?native_unfolder ~dead_events ~empty_places path properties config
           (fun path properties generic_formula->
             run_pt_with_fallback ?properties ?generic_formula ?ltl_executable:native_unfolder
               ~parse_step:"converted_pnml" ~start path config) in
   match optimized with
   | None->solve properties
   | Some(queries,(preparation:Colored_optimization.result))->
     let computed=match preparation.remaining with
       | []->Colored_input.property_result ~start "colored_property_optimization" []
       | _ when preparation.dead_events=[] && preparation.empty_places=[]
                       && preparation.remaining=queries->solve properties
       | remaining->
         with_request_properties remaining (fun path->
           solve ~dead_events:preparation.dead_events ~empty_places:preparation.empty_places (Some path)) in
     let open Yojson.Safe.Util in
     let fields=to_assoc computed in
     let computed=member "verdicts" computed |> to_assoc in
     let verdicts=List.filter_map(fun (p:Property.t)->
       Option.map(fun value->p.id,value)
         (match Hashtbl.find_opt preparation.answers p.id with
          | Some _ as verdict->verdict
          | None->List.assoc_opt p.id computed))queries in
     `Assoc(["verdicts",`Assoc verdicts;
       "colored_verdicts_reused",`Int(Hashtbl.length preparation.answers);
       "colored_dead_events",`List(List.map(fun id->`String id)preparation.dead_events);
       "colored_empty_places",`List(List.map(fun id->`String id)preparation.empty_places)]
       @ List.remove_assoc "verdicts" fields)
