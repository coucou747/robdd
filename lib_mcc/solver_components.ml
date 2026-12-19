open Status
open Solver_common
open Solver_serialization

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

