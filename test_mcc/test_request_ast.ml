open Lib_mcc

let () =
 let attempted=ref [] and deferred=ref [] in
 let run ~check id =
   check();
   let first=not(List.mem id !attempted) in
   attempted:= !attempted @ [id];
   if first && id="large" then raise Out_of_memory;
   String.length id in
 let result=Property_schedule.solve ~check:ignore ~deadline:(Unix.gettimeofday()+.5.)
   ~memory:max_int ~reclaim:ignore
   ~defer:(fun id round why->deferred:=(id,round,why)::!deferred)
   ["large",None;"fast",None;"cached",Some 42] run in
 assert(result=[5;4;42]);
 assert(!attempted=["large";"fast";"large"]);
 assert(!deferred=["large",1,Property_schedule.Memory])

let () =
 assert(not((Config.apply Config.defaults "requests-ast" "false").requests_ast));
 assert((Config.apply Config.defaults "profile-robdd-ops" "true").profile_robdd_ops);
 let place id initial={Petri.id;initial=Z.of_int initial} in
 let move id source target=Petri.Arcs.transition id [source,Z.one] [target,Z.one] in
 let net={Petri.places=[|place "a" 1;place "b" 0;place "c" 1;place "d" 0|];
   transitions=[|move "ab" 0 1;move "ba" 1 0;move "cd" 2 3|];metadata=[]} in
 let product=Option.get(Problem_graph.decompose ~check:ignore net) in
 assert(Array.length product.children=2);
 assert(product.children.(0).net.places.(0).id="a");
 assert(Array.length product.children.(0).net.transitions=2);
 assert(Array.length product.children.(1).net.transitions=1);
 let cross=Petri.Arcs.transition "cross" [0,Z.one] [3,Z.one] in
 assert(Problem_graph.decompose ~check:ignore {net with transitions=Array.append net.transitions [|cross|]}=None);
 let dag=Request_ast.create() in
 let state=Request_ast.State_count 0 in
 let state_id=Request_ast.add dag state in
 assert(Request_ast.add dag state=state_id);
 let folded=Request_optimizer.simplify(Request_ast.Product[
   Request_ast.Constant_int_request Z.one;state;Request_ast.Constant_int_request Z.one]) in
 assert(Request_ast.fingerprint folded=Request_ast.fingerprint state);
 let parent=Request_ast.add dag(Request_ast.Product[state;state]) in
 assert(parent<>state_id && Request_ast.size dag=2);
 let ordered=Request_scheduler.order dag in
 assert(List.length ordered=Request_ast.size dag);
 (match ordered with
  | [Request_ast.Pack(first,_,_);Request_ast.Pack(second,_,_)] -> assert(first=state_id && second=parent)
  | _->assert false);
 let pnml extra_transitions="<pnml xmlns='http://www.pnml.org/version-2009/grammar/pnml'><net id='n' type='http://www.pnml.org/version-2009/grammar/ptnet'><page id='p'>"^
   "<place id='a'><initialMarking><text>1</text></initialMarking></place><place id='b'/><place id='c'><initialMarking><text>1</text></initialMarking></place><place id='d'/>"^
   "<transition id='ab'/><transition id='ba'/><transition id='cd'/><transition id='dc'/>"^
   "<arc id='x0' source='a' target='ab'/><arc id='x1' source='ab' target='b'/><arc id='x2' source='b' target='ba'/><arc id='x3' source='ba' target='a'/>"^
   "<arc id='x4' source='c' target='cd'/><arc id='x5' source='cd' target='d'/><arc id='x6' source='d' target='dc'/><arc id='x7' source='dc' target='c'/>"^
   extra_transitions ^ "</page></net></pnml>" in
 let filename=Filename.temp_file "request-product" ".pnml" in
 Fun.protect ~finally:(fun()->Sys.remove filename) (fun()->
   let channel=open_out filename in output_string channel (pnml "");close_out channel;
   let state_result=Solver.run_pt filename {Config.defaults with workers=1;timeout=10.} in
   assert(state_result |> Yojson.Safe.Util.member "states" |> Yojson.Safe.Util.to_string = "4");
   assert(state_result |> Yojson.Safe.Util.member "transitions" |> Yojson.Safe.Util.to_string = "8");
   assert(state_result |> Yojson.Safe.Util.member "max_token_per_marking" |> Yojson.Safe.Util.to_string = "2");
   assert(state_result |> Yojson.Safe.Util.member "max_token_in_place" |> Yojson.Safe.Util.to_string = "1");
   assert(state_result |> Yojson.Safe.Util.member "implementation" |> Yojson.Safe.Util.to_string = "independent_components");
   assert(state_result |> Yojson.Safe.Util.member "request_plan" |> Yojson.Safe.Util.member "components" |> Yojson.Safe.Util.to_int = 2);
   let properties=Filename.temp_file "request-properties" ".xml" in
   Fun.protect ~finally:(fun()->Sys.remove properties) (fun()->
     let ch=open_out properties in
     output_string ch "<property-set><property><id>can-ab</id><formula><exists-path><finally><is-fireable><transition>ab</transition></is-fireable></finally></exists-path></formula></property><property><id>can-dc</id><formula><exists-path><finally><is-fireable><transition>dc</transition></is-fireable></finally></exists-path></formula></property><property><id>both</id><formula><exists-path><finally><conjunction><is-fireable><transition>ab</transition></is-fireable><is-fireable><transition>dc</transition></is-fireable></conjunction></finally></exists-path></formula></property><property><id>either</id><formula><exists-path><finally><disjunction><is-fireable><transition>ab</transition></is-fireable><is-fireable><transition>dc</transition></is-fireable></disjunction></finally></exists-path></formula></property><property><id>always-both</id><formula><all-paths><globally><conjunction><true/><is-fireable><transition>ab</transition></is-fireable></conjunction></globally></all-paths></formula></property></property-set>";
     close_out ch;
     let result=Solver.run_pt ~properties filename {Config.defaults with exam="ReachabilityCardinality";workers=1;timeout=10.} in
     assert(result |> Yojson.Safe.Util.member "verdicts" |> Yojson.Safe.Util.member "can-ab" = `Bool true);
     assert(result |> Yojson.Safe.Util.member "verdicts" |> Yojson.Safe.Util.member "can-dc" = `Bool true);
     assert(result |> Yojson.Safe.Util.member "verdicts" |> Yojson.Safe.Util.member "both" = `Bool true);
     assert(result |> Yojson.Safe.Util.member "verdicts" |> Yojson.Safe.Util.member "either" = `Bool true);
     assert(result |> Yojson.Safe.Util.member "verdicts" |> Yojson.Safe.Util.member "always-both" = `Bool false);
     let test_mixed () =
       let open Yojson.Safe.Util in
       let write formulas =
         let ch=open_out properties in
         Fun.protect ~finally:(fun()->close_out ch)(fun()->
           output_string ch "<property-set>";
           List.iter(fun (id,formula)->
             Printf.fprintf ch "<property><id>%s</id><formula>%s</formula></property>" id formula)formulas;
           output_string ch "</property-set>") in
       let fireable id="<is-fireable><transition>"^id^"</transition></is-fireable>" in
       let local_ef="<exists-path><finally>"^fireable "dc"^"</finally></exists-path>" in
       let local_ag="<all-paths><globally>"^fireable "ab"^"</globally></all-paths>" in
       let global_until="<exists-path><until><before>"^fireable "ab"^
         "</before><reach>"^fireable "dc"^"</reach></until></exists-path>" in
       let global_next="<all-paths><next>"^fireable "ab"^"</next></all-paths>" in
       write ["local-ef",local_ef;"global-until",global_until;"local-ag",local_ag;"global-next",global_next];
       let config={Config.defaults with exam="CTLFireability";workers=1;timeout=10.} in
       let full=Solver.run_pt ~properties filename {config with requests_ast=false} in
       let mixed=Solver.run_pt ~properties filename config in
       let expected=`Assoc["local-ef",`Bool true;"global-until",`Bool true;
         "local-ag",`Bool false;"global-next",`Bool false] in
       assert(member "verdicts" mixed=expected && member "verdicts" full=expected);
       let plan=member "request_plan" mixed in
       assert(member "execution" plan=`String "local_EF_AG_then_global");
       assert(member "local_properties" plan=`Int 2 && member "global_properties" plan=`Int 2);
       let global_ids=member "proof" mixed |> member "strategies" |> to_list
         |> List.map (member "property") in
       assert(global_ids=[`String "global-until";`String "global-next"]);
       let directory=Filename.temp_file "request-checkpoint" "" in
       Sys.remove directory;
       Unix.mkdir directory 0o700;
       let previous=Option.value ~default:"" (Sys.getenv_opt "MCC_RUN_DIR") in
       Fun.protect ~finally:(fun()->
         Unix.putenv "MCC_RUN_DIR" previous;
         Array.iter(fun file->Sys.remove(Filename.concat directory file))(Sys.readdir directory);
         Unix.rmdir directory)(fun()->
         Unix.putenv "MCC_RUN_DIR" directory;
         Progress.without_answers(fun()->
           Progress.start_answers [];
           write ["local-ef",local_ef;"global-invalid",
             "<exists-path><next>"^fireable "missing"^"</next></exists-path>"];
           (match Solver.run_pt ~properties filename config with
            | exception Status.Error(Status.Invalid_input,_)->()
            | _->assert false);
           let checkpoint=Yojson.Safe.from_file(Filename.concat directory "partial-result.json") in
           assert(checkpoint |> member "result" |> member "verdicts" =
             `Assoc["local-ef",`Bool true]))) in
     test_mixed ();
     let ch=open_out properties in
     output_string ch "<property-set><property><id>bound-ab</id><formula><place-bound><place>a</place><place>b</place></place-bound></formula></property><property><id>bound-cd</id><formula><place-bound><place>c</place><place>d</place></place-bound></formula></property></property-set>";
     close_out ch;
     let result=Solver.run_pt ~properties filename {Config.defaults with exam="UpperBounds";workers=1;timeout=10.} in
     assert(result |> Yojson.Safe.Util.member "verdicts" |> Yojson.Safe.Util.member "bound-ab" |> Yojson.Safe.Util.to_string = "1");
     assert(result |> Yojson.Safe.Util.member "verdicts" |> Yojson.Safe.Util.member "bound-cd" |> Yojson.Safe.Util.to_string = "1")));
 let check_global_transitions extra_transitions expected =
   let open Yojson.Safe.Util in
   let stutter=Filename.temp_file "request-stutter" ".pnml" in
   Fun.protect ~finally:(fun()->Sys.remove stutter)(fun()->
     let ch=open_out stutter in
     Fun.protect ~finally:(fun()->close_out ch)(fun()->
       output_string ch (pnml extra_transitions));
     let result=Solver.run_pt stutter {Config.defaults with workers=1;timeout=10.} in
     assert(result |> member "implementation" |> to_string = "independent_components");
     assert(result |> member "states" |> to_string = "4");
     assert(result |> member "transitions" |> to_string = expected)) in
 check_global_transitions "<transition id='tau'/>" "12";
 check_global_transitions "<transition id='tau'/><transition id='tau2'/>" "16";
 print_endline "Request DAG, certified component counts, local UpperBounds and local EF queries passed"

let () =
 let open Yojson.Safe.Util in
 let pnml transitions=
   "<pnml><net id='deadlock-product' type='http://www.pnml.org/version-2009/grammar/ptnet'><page id='p'>"^
   "<place id='a'><initialMarking><text>1</text></initialMarking></place><place id='b'/>"^
   "<place id='c'><initialMarking><text>1</text></initialMarking></place><place id='d'/>"^
   transitions ^ "</page></net></pnml>" in
 let move id source target =
   Printf.sprintf "<transition id='%s'/><arc id='%s-in' source='%s' target='%s'/><arc id='%s-out' source='%s' target='%s'/>"
     id id source id id id target in
 let with_net transitions run =
   let path=Filename.temp_file "request-deadlock" ".pnml" in
   Fun.protect ~finally:(fun()->Sys.remove path)(fun()->
     let ch=open_out path in
     Fun.protect ~finally:(fun()->close_out ch)(fun()->output_string ch (pnml transitions));
     run path) in
 let config={Config.defaults with exam="ReachabilityDeadlock";workers=1;timeout=10.} in
 let verdict result=member "verdicts" result |> member "deadlock" in
 let proof result=member "proof" result |> member "kind" in
 let ab=move "ab" "a" "b" and cd=move "cd" "c" "d" in
 with_net (ab ^ cd) (fun path->
   let result=Solver.run_pt path config in
   let global=Solver.run_pt path {config with requests_ast=false} in
   assert(verdict result=`Bool true && verdict result=verdict global);
   assert(member "implementation" result=`String "independent_components");
   assert(proof result=`String "independent_deadlock");
   let net=Pnml.parse path in
   let trace=member "trace" result in
   let steps=member "transitions" trace |> to_list |> List.map to_string in
   let recorded=member "markings" trace |> to_list
     |> List.map(fun marking->to_list marking |> List.map(fun v->Z.of_string(to_string v)) |> Array.of_list) in
   let rec verify marking steps recorded =
     match steps,recorded with
     | id::rest,current::tail->
       let transition=Petri.transition net id in
       assert(current=marking && Petri.enabled transition marking);
       verify (Petri.fire transition marking) rest tail
     | [],[current]->assert(current=marking && Petri.successors net marking=[])
     | _->assert false in
   verify (Petri.initial net) steps recorded;
   assert(List.sort String.compare steps=["ab";"cd"]));
 with_net (ab ^ cd ^ move "dc" "d" "c") (fun path->
   let result=Solver.run_pt path config in
   let global=Solver.run_pt path {config with requests_ast=false} in
   assert(verdict result=`Bool false && verdict result=verdict global);
   assert(proof result=`String "deadlock_free_component");
   assert(member "proof" result |> member "component" = `Int 1);
   assert(member "trace" result=`Null));
 with_net (ab ^ cd ^ move "bc" "b" "c" ^ "<transition id='tau'/>") (fun path->
   let net=Pnml.parse path in
   assert(Problem_graph.decompose ~check:ignore net=None);
   let result=Solver.run_pt path config in
   assert(verdict result=`Bool false && proof result=`String "always_enabled_transition");
   assert(member "proof" result |> member "transition" = `String "tau"));
 let overflow="<transition id='grow'/><arc id='grow-in' source='a' target='grow'/>"^
   "<arc id='grow-out' source='grow' target='b'><inscription><text>2</text></inscription></arc>" in
 let bounded=Config.apply config "bound" "1" in
 with_net (overflow ^ cd ^ move "dc" "d" "c") (fun path->
   let result=Solver.run_pt path bounded in
   assert(verdict result=`Bool false && proof result=`String "deadlock_free_component");
   assert(member "component_profiles" result |> to_list |> List.map (member "component") = [`Int 1]));
 with_net (overflow ^ cd) (fun path->
   match Solver.run_pt path bounded with
   | exception Status.Error(Status.Bound_exceeded,_)->()
   | _->assert false);
 print_endline "Independent deadlock proofs and replayed witnesses passed"

let () =
 let open Yojson.Safe.Util in
 let pnml ~lock extra =
   "<pnml><net id='reduce-product' type='http://www.pnml.org/version-2009/grammar/ptnet'><page id='p'>"^
   "<place id='a'><initialMarking><text>1</text></initialMarking></place><place id='b'/>"^
   "<place id='c'><initialMarking><text>1</text></initialMarking></place><place id='d'/>"^
   "<place id='gate'/><place id='lock'><initialMarking><text>"^lock^"</text></initialMarking></place>"^
   "<transition id='ab'/><arc id='a-in' source='a' target='ab'/><arc id='b-out' source='ab' target='b'/>"^
   "<transition id='ab-copy'/><arc id='a-copy-in' source='a' target='ab-copy'/><arc id='b-copy-out' source='ab-copy' target='b'/>"^
   "<transition id='cd'/><arc id='c-in' source='c' target='cd'/><arc id='d-out' source='cd' target='d'/>"^
   "<transition id='bridge'/><arc id='gate-in' source='gate' target='bridge'/><arc id='gate-back' source='bridge' target='gate'/>"^
   "<arc id='bridge-in' source='b' target='bridge'/><arc id='bridge-out' source='bridge' target='c'/>"^
   "<transition id='seed'/><arc id='lock-in' source='lock' target='seed'/><arc id='lock-back' source='seed' target='lock'/>"^
   "<arc id='gate-seed' source='seed' target='gate'/>"^extra^"</page></net></pnml>" in
 let write path value =
   let ch=open_out path in Fun.protect ~finally:(fun()->close_out ch)(fun()->output_string ch value) in
 let path=Filename.temp_file "request-reduced-product" ".pnml" in
 let properties=Filename.temp_file "request-reduced-properties" ".xml" in
 Fun.protect ~finally:(fun()->Sys.remove path;Sys.remove properties)(fun()->
   write path (pnml ~lock:"0" "");
   let net=Pnml.parse path in
   assert(Problem_graph.decompose ~check:ignore net=None);
   let product=Option.get(Problem_graph.decompose_after_reduction ~check:ignore net) in
   assert(List.sort String.compare product.disabled_transitions=["bridge";"seed"]);
   assert(Array.length product.children=4);
   assert(product.children.(0).original_transitions=[|0;1|]);
   let config={Config.defaults with workers=1;timeout=10.} in
   let decomposed result =
     assert(member "implementation" result=`String "independent_components");
     assert(member "request_plan" result |> member "certified_dead_transitions" = `Int 2) in
   let compare ?properties config fields =
     let optimized=Solver.run_pt ?properties path config in
     let ordinary=Solver.run_pt ?properties path {config with requests_ast=false} in
     List.iter(fun field->assert(member field optimized=member field ordinary))fields;
     optimized in
   let state_fields=["states";"transitions";"max_token_per_marking";"max_token_in_place"] in
   let result=compare config state_fields in
   decomposed result;
   assert(List.map(fun field->member field result |> to_string)state_fields=["4";"6";"2";"1"]);
   let unreduced=Solver.run_pt path {config with reduction="none"} in
   assert(member "request_plan" unreduced |> member "decomposed" = `Bool false);
   assert(List.map(fun field->member field result)state_fields=List.map(fun field->member field unreduced)state_fields);
   write properties ("<property-set><property><id>max</id><formula><place-bound>"^
     "<place>b</place><place>d</place><place>gate</place></place-bound></formula></property></property-set>");
   let upper=compare ~properties {config with exam="UpperBounds"} ["verdicts"] in
   decomposed upper;
   assert(member "verdicts" upper |> member "max" = `String "2");
   let fireable ids="<is-fireable>"^String.concat ""(List.map(fun id->"<transition>"^id^"</transition>")ids)^"</is-fireable>" in
   let quantify q op body=Printf.sprintf "<%s><%s>%s</%s></%s>" q op body op q in
   let queries=[
     "dead",quantify "exists-path" "finally" (fireable ["bridge"]);
     "dead-always",quantify "all-paths" "globally" ("<negation>"^fireable ["bridge"]^"</negation>");
     "dead-or-live",quantify "exists-path" "finally" (fireable ["bridge";"ab-copy"]);
     "global",quantify "exists-path" "next" (fireable ["seed"])] in
   write properties ("<property-set>"^String.concat ""(List.map(fun (id,formula)->
     "<property><id>"^id^"</id><formula>"^formula^"</formula></property>")queries)^"</property-set>");
   let mixed=compare ~properties {config with exam="CTLFireability"} ["verdicts"] in
   let plan=member "request_plan" mixed in
   assert(member "local_properties" plan=`Int 3 && member "global_properties" plan=`Int 1);
   assert(member "verdicts" mixed=`Assoc["dead",`Bool false;"dead-always",`Bool true;
     "dead-or-live",`Bool true;"global",`Bool false]);
   let deadlock=compare {config with exam="ReachabilityDeadlock"} ["verdicts"] in
   decomposed deadlock;
   let steps=member "trace" deadlock |> member "transitions" |> to_list |> List.map to_string in
   let final=List.fold_left(fun marking id->
     let transition=Petri.transition net id in
     assert(Petri.enabled transition marking);
     Petri.fire transition marking)(Petri.initial net)steps in
   assert(Petri.successors net final=[]);
   write path (pnml ~lock:"0"
     ("<place id='e'/><transition id='de'/><arc id='d-in' source='d' target='de'/>"^
      "<arc id='e-out' source='de' target='e'/>"^
      "<place id='isolated'><initialMarking><text>1</text></initialMarking></place>"^
      "<transition id='loop'/><arc id='loop-in' source='isolated' target='loop'/>"^
      "<arc id='loop-out' source='loop' target='isolated'/><transition id='tau'/>"));
   let refined=compare config state_fields in
   decomposed refined;
   assert(member "request_plan" refined |> member "components" = `Int 5);
   let local_states=member "components" refined |> to_list
     |> List.map(fun component->member "states" component |> to_string) in
   assert(local_states=["2";"3";"1";"1";"1"]);
   assert(member "states" refined=`String "6");
   assert(member "transitions" refined=`String "22");
   write path ("<pnml><net id='constant-guard-product' type='http://www.pnml.org/version-2009/grammar/ptnet'><page id='p'>"^
     "<place id='a'><initialMarking><text>1</text></initialMarking></place><place id='b'/>"^
     "<place id='c'><initialMarking><text>1</text></initialMarking></place><place id='d'/>"^
     "<place id='gate'><initialMarking><text>1</text></initialMarking></place>"^
     "<transition id='ab'/><arc id='a-in' source='a' target='ab'/><arc id='b-out' source='ab' target='b'/>"^
     "<transition id='cd'/><arc id='c-in' source='c' target='cd'/><arc id='d-out' source='cd' target='d'/>"^
     "<arc id='gate-ab-in' source='gate' target='ab'/><arc id='gate-ab-back' source='ab' target='gate'/>"^
     "<arc id='gate-cd-in' source='gate' target='cd'/><arc id='gate-cd-back' source='cd' target='gate'/>"^
     "</page></net></pnml>");
   assert(Problem_graph.decompose ~check:ignore (Pnml.parse path)=None);
   let constant_guard=compare config state_fields in
   assert(member "implementation" constant_guard=`String "independent_components");
   assert(List.map(fun field->member field constant_guard |> to_string)state_fields=["4";"4";"3";"1"]);
   write path (pnml ~lock:"1" "");
   assert(Problem_graph.decompose_after_reduction ~check:ignore (Pnml.parse path)=None));
 print_endline "Certified dead transitions expose exact independent products"

let () =
 let open Yojson.Safe.Util in
 let model,net_out=Filename.open_temp_file "marking-only-product" ".pnml" in
 let properties,queries=Filename.open_temp_file "marking-only-queries" ".xml" in
 Fun.protect ~finally:(fun()->close_out_noerr net_out;close_out_noerr queries;
   Sys.remove model;Sys.remove properties)(fun()->
   output_string net_out "<pnml><net id='n' type='http://www.pnml.org/version-2009/grammar/ptnet'><page id='p'>";
   List.iter(fun (source,target)->
     Printf.fprintf net_out "<place id='%s'><initialMarking><text>1</text></initialMarking></place><place id='%s'/><transition id='move_%s'/><arc id='pre_%s' source='%s' target='move_%s'/><arc id='post_%s' source='move_%s' target='%s'/>"
       source target source source source source source source target)
     ["a","b";"c","d";"e","f"];
   output_string net_out "<transition id='loop'/>";
   List.iter(fun place->Printf.fprintf net_out "<arc id='in_%s' source='%s' target='loop'/><arc id='out_%s' source='loop' target='%s'/>" place place place place) ["a";"c";"e"];
   output_string net_out "</page></net></pnml>";
   close_out net_out;
   let net=Pnml.parse model in
   assert(Problem_graph.decompose ~check:ignore net=None);
   output_string queries "<property-set><property><id>cross</id><formula><exists-path><finally><integer-le><integer-constant>2</integer-constant><tokens-count><place>b</place><place>d</place></tokens-count></integer-le></finally></exists-path></formula></property></property-set>";
   close_out queries;
   let config={Config.defaults with exam="ReachabilityCardinality";workers=1;timeout=15.} in
   let reduced=Solver.run_pt ~properties model config in
   let full=Solver.run_pt ~properties model {config with requests_ast=false} in
   assert(member "verdicts" reduced=`Assoc["cross",`Bool true]);
   assert(member "verdicts" reduced=member "verdicts" full);
   assert(member "request_plan" reduced |> member "components" = `Int 3);
   assert(member "component_profiles" reduced |> to_list |> List.map(member "projected_components") = [`List[`Int 0;`Int 1]]));
 print_endline "Marking-only reachability projects past guarded self-loops"
