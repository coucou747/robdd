open Lib_mcc
open Mcc_test_common

let test_colored_slots () =
  let sort id body=Printf.sprintf "<namedsort id='%s'>%s</namedsort>" id body in
  let usersort id=Printf.sprintf "<usersort declaration='%s'/>" id in
  let finite values="<finiteenumeration>"^String.concat "" (List.map(fun id->
      Printf.sprintf "<feconstant id='%s'/>" id)values)^"</finiteenumeration>" in
  let variable id sort=Printf.sprintf "<variabledecl id='%s'>%s</variabledecl>" id (usersort sort) in
  let sub text="<subterm>"^text^"</subterm>" in
  let token value="<structure><numberof>"^sub "<numberconstant value='1'><positive/></numberconstant>"
                  ^sub value^"</numberof></structure>" in
  let bind id=Printf.sprintf "<variable refvariable='%s'/>" id in
  let packet="<tuple>"^sub(bind "a")^sub(bind "b")^"</tuple>" in
  let place id sort marking=Printf.sprintf "<place id='%s'><type><structure>%s</structure></type>%s</place>"
      id (usersort sort) marking in
  let arc id src dst value=Printf.sprintf
      "<arc id='%s' source='%s' target='%s'><hlinscription>%s</hlinscription></arc>" id src dst (token value) in
  let header residents="<pnml><net id='test' type='http://www.pnml.org/version-2009/grammar/symmetricnet'>"
    ^"<declaration><structure><declarations>"
    ^sort "A" (finite residents)^sort "B" (finite ["blue";"red";"green"])
    ^sort "AB" ("<productsort>"^usersort "A"^usersort "B"^"</productsort>")
    ^variable "a" "A"^variable "b" "B"^variable "c" "B"^variable "other" "A"
    ^"</declarations></structure></declaration><page id='page'>" in
  let body=place "start" "A" ("<hlinitialMarking>"^token("<all>"^usersort "A"^"</all>")^"</hlinitialMarking>")
    ^place "packet" "AB" ""^place "permit" "B" ""^place "done" "A" ""
    ^"<transition id='pick'/><transition id='finish'><condition><structure><equality>"
    ^sub(bind "b")^sub "<useroperator declaration='blue'/>"
    ^"</equality></structure></condition></transition>"
    ^arc "a1" "start" "pick" (bind "a")^arc "a2" "pick" "packet" packet
    ^arc "a3" "pick" "permit" (bind "c")^arc "a4" "packet" "finish" packet
    ^arc "a5" "permit" "finish" (bind "b")^arc "a6" "finish" "done" (bind "a") in
  let model ?(residents=["resident"]) extra=header residents^body^extra^"</page></net></pnml>" in
  let config={Config.defaults with auto_strat=true} in
  temp (model (place "unused" "B" "")) (fun model_path->
      let plan=Option.get(Colored_slots.compile ~check:ignore model_path) in
      let places=Array.of_list(List.mapi(fun i id->
        Petri.{id; initial=(if i=0 then Z.one else Z.zero)})
        ["start_resident";"packet_resident_blue";"packet_resident_red";
         "packet_resident_green";"permit_blue";"permit_red";"permit_green";
         "done_resident"]) in
      let picks=List.concat_map(fun packet->
        List.map(fun permit->
          Petri.Arcs.transition (Printf.sprintf "p%d%d" packet permit)
            [0,Z.one] [packet,Z.one;permit,Z.one]) [4;5;6]) [1;2;3] in
      let finish=Petri.Arcs.transition "f" [1,Z.one;4,Z.one] [7,Z.one] in
      let net=Petri.{places;transitions=Array.of_list(finish::picks);metadata=[]} in
      let check=ignore in
      let unfolding=Result.get_ok(Colored_slots.verify_unfolding ~check plan net) in
      let changed=Array.copy net.transitions in
      changed.(0)<-Petri.Arcs.transition "f" [1,Z.one;4,Z.of_int 2] [7,Z.one];
      assert(Result.is_error(Colored_slots.verify_unfolding ~check plan {net with transitions=changed}));
      let queries=Option.get(Colored_solve.unfolded_ctl_queries ~check plan unfolding
        Property.[{id="family";formula=Fireable(List.map(fun (t:Petri.transition)->t.id)picks)};
                  {id="binding";formula=EF(Fireable ["p14"])};
                  {id="finish";formula=EF(Fireable ["f"])}]) in
      let properties=List.map fst queries in
      let observations=List.concat_map snd queries in
      assert(List.length observations=1);
      let observed=Colored_slots.with_binding_observations plan observations in
      let quotient=Colored_slots.explore ~check ~memory:1_000_000_000
          ?symmetry:(Colored_slots.Symmetry.create observed)
          ~on_round:(fun _ _->()) observed in
      assert(Colored_solve.verdicts ~check ~properties observed quotient=
        ["family",`Bool true;"binding",`Bool true;"finish",`Bool true]));
  temp (model "") (fun model_path->
      let plan=Option.get(Colored_slots.compile ~check:ignore model_path) in
      let graph=Colored_slots.explore ~check:ignore ~memory:1_000_000_000
          ~on_round:(fun _ _->()) plan in
      let states_for name=Array.to_list graph.markings |> List.filter(fun m->
          Z.equal (Colored_slots.token_total plan m name) Z.one) in
      assert(Array.length graph.markings=11);
      assert(List.length(states_for 1)=9);
      assert(List.length(states_for 3)=1);
      let result=Solver.run model_path config in
      let selection=Solver.inspect_auto_strat model_path config in
      let open Yojson.Safe.Util in
      assert(member "states" result=`String "11");
      assert(member "deadlocks" result=`String "9");
      assert(member "auto_strategy_history" result=
             member "auto_strategy_history" selection);
      let open Property in
      let target=Le(Constant Z.one,Tokens ["done"]) in
      let properties=[{id="can_finish";formula=EF(Fireable ["finish"])};
                      {id="must_finish";formula=AF target};
                      {id="reachable";formula=EF target}] in
      let expected=["can_finish",`Bool true;"must_finish",`Bool false;"reachable",`Bool true] in
      assert(Colored_solve.verdicts ~check:ignore ~properties plan graph=expected);
      let symmetry=Option.get(Colored_slots.Symmetry.create plan) in
      let quotient=Colored_slots.explore ~check:ignore ~memory:1_000_000_000 ~symmetry
          ~on_round:(fun _ _->()) plan in
      assert(Array.length quotient.markings=7);
      assert(Colored_solve.verdicts ~check:ignore ~properties plan quotient=expected);
      let representatives=Colored_slots.States.create 7 in
      Array.iteri(fun i m->Colored_slots.States.add representatives m i)quotient.markings;
      let project m=Colored_slots.Symmetry.normalize ~check:ignore plan symmetry m
                    |> Colored_slots.States.find representatives in
      let projected=Array.map project graph.markings in
      Array.iteri(fun i _->
          let collect graph state =
            let edges=ref [] in
            Colored_slots.iter_edges graph state (fun event target->
                edges:=(event,target)::!edges);
            List.rev !edges in
          let expected=List.map(fun(event,j)->event,projected.(j))(collect graph i) in
          assert(List.sort_uniq Stdlib.compare expected =
                 List.sort_uniq Stdlib.compare (collect quotient projected.(i))))graph.markings;
      let properties_xml="<property-set><property><id>can_finish</id><formula><exists-path><finally>"
        ^"<is-fireable><transition>finish</transition></is-fireable></finally></exists-path></formula>"
        ^"</property></property-set>" in
      temp properties_xml (fun properties->
          let config={config with exam="ReachabilityFireability"} in
          let result=Solver.run ~properties model_path config in
          assert(member "states" result=`Null);
          assert(member "symmetry_states" result=`String "7");
          assert(member "can_finish" (member "verdicts" result)=`Bool true);
          let history=member "auto_strategy_history" (Solver.inspect_auto_strat model_path config) in
          assert(member "auto_strategy_history" result=history));
      let property id formula="<property><id>"^id^"</id><formula>"^formula^"</formula></property>" in
      let ef target="<exists-path><finally>"^target^"</finally></exists-path>" in
      let ag target="<all-paths><globally>"^target^"</globally></all-paths>" in
      let at_least place n="<integer-le><integer-constant>"^string_of_int n
        ^"</integer-constant><tokens-count><place>"^place^"</place></tokens-count></integer-le>" in
      let config={config with exam="ReachabilityCardinality"} in
      let run_cardinality body ~reason ~complete ~states ~expected =
        temp ("<property-set>"^body^"</property-set>") (fun properties->
            let result=Solver.run model_path ~properties config in
            assert(member "reachability_complete" result=`Bool complete);
            assert(member "symmetry_states" result=states);
            assert(member "verdicts" result=`Assoc expected);
            assert(result |> member "auto_strategy" |> member "reason" = `String reason);
            let history=member "auto_strategy_history" (Solver.inspect_auto_strat ~properties model_path config) in
            assert(member "auto_strategy_history" result=history)) in
      let witnessed=property "can_finish" (ef(at_least "done" 1)) ^
                    property "always_start" (ag(at_least "start" 1)) in
      let expected=["can_finish",`Bool true;"always_start",`Bool false] in
      let witnesses="parametric_colored_cardinality_witnesses" in
      run_cardinality witnessed ~reason:witnesses ~complete:false ~states:`Null ~expected;
      (* The nonlinear target still exercises exhaustion after linear proofs. *)
      let done_count="<tokens-count><place>done</place></tokens-count>" in
      let unreachable="<integer-le><integer-constant>2</integer-constant><integer-product>"
        ^done_count^done_count^"</integer-product></integer-le>" in
      run_cardinality
        (witnessed ^ property "unreachable" (ef unreachable) ^
         property "invariant" (ag(at_least "done" 0)))
        ~reason:witnesses ~complete:true ~states:(`String "7")
        ~expected:(expected @ ["unreachable",`Bool false;"invariant",`Bool true]);
      run_cardinality (witnessed ^ property "nested" (ef(ef(at_least "done" 1))))
        ~reason:"parametric_colored_symmetry" ~complete:true ~states:(`String "7")
        ~expected:(expected @ ["nested",`Bool true]));
  temp (model (arc "unsafe" "pick" "packet" packet)) (fun path->
      assert(Colored_slots.compile ~check:ignore path=None));

  let retire=place "retired" "A" ""^"<transition id='retire'/>"
    ^arc "retire_in" "done" "retire" (bind "a")
    ^arc "retire_out" "retire" "retired" (bind "a") in
  temp (model ~residents:["r1";"r2";"r3"] retire) (fun model_path->
      let plan=Option.get(Colored_slots.compile ~check:ignore model_path) in
      let open Property in
      let goal=Neg(Le(Tokens["retired"],Constant Z.one)) in
      let score=Colored_witness.scores ~check:ignore plan in
      let initial=Colored_slots.initial in
      assert(score goal initial=Some(Z.of_int 4,Z.of_int 2));
      assert(score (Or[False;goal]) initial=score goal initial);
      assert(score (And[False;goal]) initial=None);
      let file extra="<property-set><property><id>always-small</id><formula><all-paths><globally>"
        ^"<integer-le><tokens-count><place>retired</place></tokens-count><integer-constant>1</integer-constant></integer-le>"
        ^"</globally></all-paths></formula></property>"^extra^"</property-set>" in
      let config={config with exam="ReachabilityCardinality";timeout=10.} in
      let open Yojson.Safe.Util in
      temp (file "") (fun properties->
          let result=Solver.run ~properties model_path config in
          assert(member "verdicts" result=`Assoc["always-small",`Bool false]);
          assert(member "reachability_complete" result=`Bool false);
          let exploration=member "exploration" result in
          assert(member "rounds" exploration=`Int 0);
          let evidence=List.hd(to_list(member "witnesses" exploration)) in
          assert(member "id" evidence=`String "always-small");
          assert(member "method" evidence=`String "greedy");
          assert(to_int(member "depth" evidence)>=6));
      let impossible="<property><id>too-many</id><formula><exists-path><finally><integer-le>"
        ^"<integer-constant>10</integer-constant><integer-product>"
        ^"<tokens-count><place>retired</place></tokens-count><tokens-count><place>retired</place></tokens-count>"
        ^"</integer-product></integer-le></finally></exists-path></formula></property>" in
      temp (file impossible) (fun properties->
          let result=Solver.run ~properties model_path config in
          assert(member "reachability_complete" result=`Bool true);
          assert(member "verdicts" result=`Assoc["always-small",`Bool false;"too-many",`Bool false])));

  let blue_packet="<tuple>"^sub(bind "a")^sub "<useroperator declaration='blue'/>"^"</tuple>" in
  let guarded_loop name op =
    "<transition id='"^name^"'><condition><structure><"^op^">"^sub(bind "a")^sub(bind "other")
    ^"</"^op^"></structure></condition></transition>"
    ^arc (name^"_pre") "packet" name blue_packet^arc (name^"_post") name "packet" blue_packet in
  temp (model ~residents:["first";"second";"different";"fresh"]
          (guarded_loop "equal" "equality"^guarded_loop "unequal" "inequality")) (fun path->
      let open Colored_slots in
      let plan=Option.get(compile ~check:ignore path) in
      let names=Array.to_list(Array.map place_id (places plan)) |> index in
      let update_place name rank delta m=update plan m (Hashtbl.find names name) rank delta in
      (* Two blue packets are interchangeable. The red packet distinguishes
         its owner and the remaining resident is still in the initial place. *)
      let packet_place=(places plan).(Hashtbl.find names "packet") in
      let state=initial
        |> update_place "start" 0 (-1) |> update_place "start" 1 (-1) |> update_place "start" 2 (-1)
        |> update_place "packet" 0 1 |> update_place "packet" 1 1
        |> update_place "packet" (2+(place_strides packet_place).(1)) 1
        |> update_place "permit" 0 3 in
      let symmetry=Option.get(Symmetry.create plan) in
      let bindings=Symmetry.bindings plan symmetry state in
      assert(Symmetry.anchor_class_bindings bindings=[0,[0;1];1,[0;1]]);
      let count ?symmetry id =
        let event=Option.get(Array.find_opt(fun e->event_id e=id)(events plan)) in
        let count=ref 0 in
        each_successor ~check:ignore ?symmetry plan event state (fun _->incr count);
        !count in
      assert(count "finish"=2 && count ~symmetry:bindings "finish"=1);
      assert(count "equal"=2 && count ~symmetry:bindings "equal"=1);
      (* A second color can still come from the same class, another class or
         the fresh colors when the guard requires it to differ. *)
      assert(count "unequal"=6 && count ~symmetry:bindings "unequal"=3))

let case_1 () = test_colored_slots ()

let case_2 () =
  let source domain first second = Printf.sprintf {|
<pnml>
  <net id="n" type="http://www.pnml.org/version-2009/grammar/symmetricnet">
    <declaration><structure><declarations>
      <namedsort id="C">%s</namedsort>
      <namedsort id="P"><productsort><usersort declaration="C"/><usersort declaration="C"/></productsort></namedsort>
      <variabledecl id="x"><usersort declaration="C"/></variabledecl>
    </declarations></structure></declaration>
    <page id="page">
      <place id="source">
        <type><structure><usersort declaration="P"/></structure></type>
        <hlinitialMarking><structure><numberof><subterm><tuple>
          <subterm>%s</subterm><subterm>%s</subterm>
        </tuple></subterm></numberof></structure></hlinitialMarking>
      </place>
      <place id="target"><type><structure><usersort declaration="P"/></structure></type></place>
      <transition id="move"><condition><structure><equality>
        <subterm><tuple><subterm><variable refvariable="x"/></subterm><subterm>%s</subterm></tuple></subterm>
        <subterm><tuple><subterm>%s</subterm><subterm>%s</subterm></tuple></subterm>
      </equality></structure></condition></transition>
      <arc id="in" source="source" target="move"><hlinscription><structure><numberof><subterm><tuple>
        <subterm><variable refvariable="x"/></subterm><subterm>%s</subterm>
      </tuple></subterm></numberof></structure></hlinscription></arc>
      <arc id="out" source="move" target="target"><hlinscription><structure><tuple>
        <subterm><predecessor><subterm><variable refvariable="x"/></subterm></predecessor></subterm>
        <subterm>%s</subterm>
      </tuple></structure></hlinscription></arc>
    </page>
  </net>
</pnml>|} domain first second second first second second second in
  let check domain first second =
    temp (source domain first second) (fun path->
      let model=Colored_input.load ~check:ignore path in
      let open Colored_pnml in
      let initial=Simulation.initial model in
      let next=ref [] in
      Simulation.each_successor ~check:ignore model (Simulation.prepare model).(0) initial
        (fun marking->next:=marking.Simulation.bags::!next);
      assert(!next=[ [|Model.Int_map.empty; Model.Int_map.singleton 3 Z.one|] ]);
      temp "" (fun unfolded->
          Out_channel.with_open_bin unfolded (Unfold.write ~check:ignore ~max_bytes:65536 model);
          let net=Pnml.parse unfolded in
          assert(Array.length net.transitions=1);
          let graph=Explicit.explore ~bound:Z.one net in
          assert(Array.length graph.states=2))) in
  check {|<finiteenumeration><feconstant id="a"/><feconstant id="b"/></finiteenumeration>|}
    {|<useroperator declaration="a"/>|} {|<useroperator declaration="b"/>|};
  let range={|<finiteintrange start="8" end="9"/>|} in
  let literal value=
    Printf.sprintf {|<finiteintrangeconstant value="%d">%s</finiteintrangeconstant>|} value range in
  check range (literal 8) (literal 9)

let case_3 () =
  let open Colored_pnml in
  let open Model in
  let ranged name low high =
    {name; size=high-low+1; domain=Range(Z.of_int low,Z.of_int high)} in
  let large=ranged "large" (-4) 4091 and other=ranged "other" 97 4192 in
  let x={sort=large;value=Variable 0} and y={sort=other;value=Variable 1} in
  let constant n={sort=other;value=Constant(n-97)} in
  let guard=And [Compare(Eq,x,y); Compare(Le,constant 100,y); Compare(Lt,y,constant 102)] in
  let event={id="equal_in_window";inputs=[];outputs=[];guard;variables=[0;1]} in
  let model={places=[||];events=[|event|];variables=[|large;other|]} in
  let enumerate guard =
    let env=[|-1;-1|] and choices=ref [] and visits=ref 0 in
    let search=Bindings.prepare ~check:ignore model {event with guard} in
    Bindings.complete ~check:(fun()->incr visits) search env
      (fun env->choices:=(env.(0),env.(1))::!choices);
    assert(env=[|-1;-1|]);
    List.sort Stdlib.compare !choices,!visits in
  let choices,visits=enumerate guard in
  assert(choices=[104,3;105,4] && visits=4);
  let choices,_=enumerate (And [Compare(Eq,y,constant 100);
    Or [Compare(Eq,x,constant 100);Compare(Eq,x,constant 102)]]) in
  assert(choices=[104,3;106,3])

let case_4 () =
  let open Colored_pnml in
  let open Model in
  let bit = {name="bit";size=2;domain=Enumeration true} in
  let pair = {name="pair";size=4;domain=Product [|bit;bit|]} in
  let constant n = {sort=bit;value=Constant n} in
  let var n = {sort=bit;value=Variable n} in
  let tuple key value = {sort=pair;value=Tuple [|constant key;value|]} in
  let arc key value = {place=0;inscription=Number(Z.one,tuple key value)} in
  let x = var 0 and y = var 1 in
  let place = {id="state";sort=pair;initial=Int_map.of_list [0,Z.one;2,Z.one]} in
  let rotate = {id="rotate";inputs=[arc 0 x;arc 1 x];
    outputs=[arc 0 {sort=bit;value=Shift(x,1)};arc 1 x];guard=True;variables=[0]} in
  let copy = {id="copy";inputs=[arc 1 x;arc 0 y];outputs=[arc 1 y;arc 0 y];
    guard=Compare(Ne,x,y);variables=[0;1]} in
  let model = {places=[|place|];events=[|rotate;copy|];variables=[|bit;bit|]} in
  let check () = () in
  assert (Simulation.functional_coordinates ~check model = [0,0]);
  assert (conserves_place model 0);
  assert (Simulation.state_space ~check ~memory:(64*1024*1024) ~progress:ignore model = (4,0));
  assert (Simulation.functional_state_space ~check ~memory:(64*1024*1024)
    ~progress:ignore model [0,0] = (4,0));
  temp "" (fun path->
      Out_channel.with_open_bin path (Unfold.write ~check ~max_bytes:65536 model);
      let net = Pnml.parse path in
      let graph = Explicit.explore ~bound:Z.one net in
      let plans = Simulation.prepare model in
      assert (Array.length graph.states = 4);
      Array.iteri (fun index tokens->
          let initial = Array.fold_left (fun (rank,bag) weight->
              rank+1,add_token rank weight bag) (0,Int_map.empty) tokens |> snd in
          let marking = Simulation.initial {model with places=[|{place with initial}|]} in
          let colored_edges = ref [] in
          Array.iteri (fun event plan->
              Simulation.each_successor ~check model plan marking (fun next->
                  let tokens = Array.init pair.size (fun rank->
                      Option.value ~default:Z.zero (Int_map.find_opt rank next.bags.(0))) in
                  colored_edges := (event,tokens)::!colored_edges)) plans;
          let pt_edges = List.map (fun (id,target)->
              let separator = String.index id '_' in
              let event = int_of_string (String.sub id 1 (separator-1)) in
              event,graph.states.(target)) graph.edges.(index) in
          assert (List.sort Stdlib.compare pt_edges = List.sort Stdlib.compare !colored_edges)) graph.states);
  let table = {id="table";sort=bit;initial=Int_map.singleton 0 Z.one} in
  let read = {place=1;inscription=Number(Z.one,x)} in
  let with_reads event reads =
    {event with inputs=reads @ event.inputs;outputs=reads @ event.outputs} in
  let overdraw = with_reads {rotate with id="overdraw"} [read;read] in
  let model = {model with places=[|place;table|];events=[|with_reads rotate [read];copy;overdraw|]} in
  assert (constant_marking model 1);
  assert (Simulation.state_space ~check ~memory:(64*1024*1024) ~progress:ignore model = (3,1));
  temp "" (fun path->
      Out_channel.with_open_bin path (Unfold.write ~check ~max_bytes:65536 model);
      let net = Pnml.parse path in
      assert (Array.length net.places = 5);
      assert (Array.length net.transitions = 3);
      let graph = Explicit.explore ~bound:Z.one net in
      assert (Array.length graph.states = 3);
      let deadlocks = Array.fold_left (fun n edges->if edges=[] then n+1 else n) 0 graph.edges in
      assert (deadlocks = 1))

let case_5 () =
  let open Colored_pnml in
  let open Model in
  let check = ignore in
  let key = {name="station";size=3;domain=Enumeration false} in
  let value = {name="counter";size=64;domain=Range(Z.zero,Z.of_int 63)} in
  let pair = {name="station_counter";size=192;domain=Product [|key;value|]} in
  let station = {sort=key;value=Variable 0} in
  let tuple n = {sort=pair;value=Tuple [|station;{sort=value;value=Constant n}|]} in
  let arc place expression = {place;inscription=Number(Z.one,expression)} in
  let places = [|
    {id="active";sort=pair;initial=Int_map.singleton 71 (Z.of_int 2)};
    {id="paused";sort=pair;initial=Int_map.empty};
    {id="attempts";sort=key;initial=Int_map.empty}
  |] in
  let pause = {id="pause";inputs=[arc 0 (tuple 7)];outputs=[arc 1 (tuple 23)];
               guard=True;variables=[0]} in
  let count = {pause with id="pause_and_count";outputs=arc 2 station::pause.outputs} in
  let model = {places;events=[|pause;count|];variables=[|key|]} in
  let layout = Option.get (Packed.detect ~check model) in
  assert (layout.bits = 14 && layout.residual = [|2|]);
  let expected = (6,3) in
  assert (Packed.state_space ~check ~memory:(64*1024*1024) ~progress:ignore model layout = expected);
  assert (Simulation.state_space ~check ~memory:(64*1024*1024) ~progress:ignore model = expected);
  temp "" (fun path->
      Out_channel.with_open_bin path (Unfold.write ~check ~max_bytes:65536 model);
      let graph = Explicit.explore ~bound:(Z.of_int 2) (Pnml.parse path) in
      let deadlocks = Array.fold_left (fun n edges->if edges=[] then n+1 else n) 0 graph.edges in
      assert ((Array.length graph.states,deadlocks) = expected));
  let create = {pause with id="create";inputs=[];outputs=[arc 0 (tuple 7)]} in
  assert (Packed.detect ~check {model with events=[|pause;count;create|]} = None)


let run () =
  case_1 ();
  case_2 ();
  case_3 ();
  case_4 ();
  case_5 ()
