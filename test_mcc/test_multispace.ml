open Lib_mcc

let check () = ()
let z = Z.of_int

let phase_net ?(cross_pre=3) ?(cross_post=["reserve", 5]) ?(unbounded=false)
    ?(closed=false) ?(extra=[]) ?(initial_b=0) () =
  let names = ["A", 1; "B", initial_b; "x", 0; "supply", 3; "waste", 0;
    "reserve", 0; "y", 0; "persistent", 0; "credit", 2] @
    (if unbounded then ["unbounded", 0] else []) in
  let index = Hashtbl.create 16 in
  let places = Array.of_list (List.mapi (fun i (id, tokens) ->
    Hashtbl.add index id i;
    Petri.{id; initial=z tokens}
  ) names) in
  let event (id, pre, post) =
    let arcs = List.map (fun (place, n) -> Hashtbl.find index place, z n) in
    Petri.Arcs.transition id (arcs pre) (arcs post) in
  let in_a id pre post = id, ("A",1)::pre, ("A",1)::post in
  let in_b id pre post = id, ("B",1)::pre, ("B",1)::post in
  let events = [
    in_a "load" ["supply",1] ["x",1];
    in_a "load_alias" ["supply",1] ["x",1];
    in_a "discard" ["supply",1] ["waste",1];
    in_b "process" ["reserve",1] ["y",1];
    "start", ["A",1;"x",cross_pre;"credit",1], ("B",1)::("persistent",1)::cross_post;
    "stutter", ["waste",1], ["waste",1];
  ] in
  let events = if closed then events else
    in_a "save" ["credit",1] ["persistent",1] ::
    in_b "spend" ["persistent",1] ["credit",1] :: events in
  let events = if unbounded then in_a "grow" [] ["unbounded",1] :: events else events in
  { Petri.places; transitions=Array.of_list (List.map event (events @ extra)); metadata=[] }

let config = { Config.defaults with workers=1; requests_ast=false }

let json = Yojson.Safe.Util.member

let prepare ?(config=config) net =
  let global = Symbolic.prepare ~check net config in
  Multispace.prepare ~check net config global

let certified ?(config=config) net =
  match prepare ~config net with
  | Ok plan -> plan
  | Error info -> failwith (Yojson.Safe.to_string info)

let assert_rejected ?reason net =
  match prepare ~config:{config with multispace="force"} net with
  | Ok _ -> failwith "uncertified net accepted"
  | Error info -> Option.iter (fun expected -> assert (json "reason" info = `String expected)) reason

module Compare (B : Robdds.Intf.S with type var=int) = struct
  module M = Multispace.Make(B)
  module S = Symbolic.Make(B)

  let check_net ~backend ~plan ~expect_transfer net =
    let solution = M.solve ~check ~progress:ignore ~backend plan in
    let explicit = Explicit.explore ~bound:(z 10) net in
    let global = S.Compile.compile_prepared ~check ~backend (Symbolic.prepare ~check net config) net config in
    let global_reached = S.Explore.explore ~check global in
    let states = M.count solution in
    let transitions,max_tokens,max_place=M.state_space_metrics ~check solution in
    let explicit_transitions = Array.fold_left (fun n es -> n+List.length es) 0 explicit.edges in
    let explicit_max_tokens=Array.fold_left(fun maximum marking->
      max maximum (Array.fold_left Z.add Z.zero marking))Z.zero explicit.states in
    let explicit_max_place=Array.fold_left(fun maximum marking->
      Array.fold_left Z.max maximum marking)Z.zero explicit.states in
    assert (Z.equal states (z (Array.length explicit.states)));
    assert (Z.equal transitions (z explicit_transitions));
    assert (Z.equal max_tokens explicit_max_tokens);
    assert (Z.equal max_place explicit_max_place);
    assert (Z.to_string states = B.count_exact (S.Model.vars global) global_reached);
    let decoded = ref [] and crossed = ref false in
    let replay target (ids, markings) =
      let rec steps ids markings = match ids, markings with
        | [], [final] -> assert (final = target)
        | id::rest, before::(after::_ as next) ->
          assert (Petri.fire (Petri.transition net id) before = after);
          steps rest next
        | _ -> failwith "invalid witness length" in
      assert (List.hd markings = Petri.initial net);
      steps ids markings in
    M.iter solution (fun marking ->
      decoded := marking :: !decoded;
      let local = Option.get (M.witness ~check solution marking) in
      let global_path = Option.get (S.Witness.witness ~check global ~reached:global_reached ~target:(S.Model.marking global marking)) in
      if List.mem "start" (fst local) then crossed := true;
      replay marking local;
      replay marking global_path
    );
    assert (!crossed = expect_transfer);
    assert (List.sort compare !decoded = List.sort compare (Array.to_list explicit.states));
    let invalid = Petri.initial net in
    invalid.(1) <- Z.one;
    assert (M.witness ~check solution invalid = None)
end

module Table_bdd = Robdds.Table.Make(Symbolic.V)
module Native_bdd = Robdds.C68MT.Make(struct let workers=1 let segments=64 end)(Symbolic.V)
module Table = Compare(Table_bdd)
module Native = Compare(Native_bdd)

let with_pnml (net : Petri.t) run =
  let path, out = Filename.open_temp_file "multispace" ".pnml" in
  Fun.protect ~finally:(fun () -> close_out_noerr out; Sys.remove path) (fun () ->
    let print fmt = Printf.fprintf out fmt in
    print "<pnml><net id='test' type='http://www.pnml.org/version-2009/grammar/ptnet'><page id='p'>";
    Array.iter (fun (p : Petri.place) ->
      print "<place id='%s'><initialMarking><text>%s</text></initialMarking></place>"
        p.id (Z.to_string p.initial)
    ) net.places;
    Array.iteri (fun i (tr : Petri.transition) ->
      print "<transition id='%s'/>" tr.id;
      let arc j source target w =
        print "<arc id='arc_%d_%d' source='%s' target='%s'><inscription><text>%s</text></inscription></arc>"
          i j source target (Z.to_string w) in
      let id p = net.places.(p).id in
      List.iteri (fun j (p,w) -> arc j (id p) tr.id w) tr.pre;
      List.iteri (fun j (p,w) -> arc (List.length tr.pre+j) tr.id (id p) w) tr.post
    ) net.transitions;
    print "</page></net></pnml>";
    close_out out;
    run path)

let () =
  let reset = phase_net ~closed:true () in
  let automatic = certified reset in
  Table.check_net ~backend:Config.Table ~plan:automatic ~expect_transfer:true reset;
  Native.check_net ~backend:Config.C68mt ~plan:automatic ~expect_transfer:true reset;
  let force = {config with multispace="force"} in
  let force_legacy = {force with reduction="none"; bound=z 5} in
  let persistent = phase_net ~cross_pre:2 () in
  assert_rejected ~reason:"local_layout_not_narrower" persistent;
  let retained = certified ~config:force_legacy persistent in
  Table.check_net ~backend:Config.Table ~plan:retained ~expect_transfer:true persistent;
  Native.check_net ~backend:Config.C68mt ~plan:retained ~expect_transfer:true persistent;
  let no_entry = {reset with Petri.transitions=Array.map (fun (tr : Petri.transition) ->
    if tr.id <> "start" then tr else
    let waste = Petri.place_index reset "waste", Z.one in
    Petri.Arcs.transition tr.id (waste::tr.pre) (waste::tr.post)
  ) reset.transitions} in
  Table.check_net ~backend:Config.Table ~plan:(certified ~config:force_legacy no_entry) ~expect_transfer:false no_entry;
  let only_control = {
    Petri.places=Array.sub reset.places 0 2;
    transitions=[|Petri.Arcs.transition "start" [0,Z.one] [1,Z.one]|];
    metadata=[];
  } in
  let zero_bits = certified only_control in
  assert (Multispace.required_variables zero_bits = 0);
  Native.check_net ~backend:Config.C68mt ~plan:zero_bits ~expect_transfer:true only_control;
  assert_rejected ~reason:"retained_place_without_certified_bound" (phase_net ~unbounded:true ());
  assert_rejected (phase_net ~initial_b:1 ());
  assert_rejected (phase_net ~extra:["lose_a", ["A",1], []] ());
  assert_rejected (phase_net ~extra:["return", ["B",1], ["A",1]] ());
  assert_rejected (phase_net ~extra:["another_start", ["A",1], ["B",1]] ());
  with_pnml reset (fun path ->
      let auto = Solver.run path {config with requests_ast=true} in
    let auto_profile = Solver.run path {config with auto_strat=true} in
    let global = Solver.run path {config with multispace="off"} in
    let explicit = Solver.run path {config with strategy="explicit"} in
    assert (json "implementation" auto = `String "multispace");
    assert (json "implementation" auto_profile = `String "multispace");
    assert (json "execution" (json "request_plan" auto) = `String "multispace");
    assert (json "states" auto = `String "16");
    List.iter (fun key ->
      assert (json key auto = json key global);
      assert (json key auto = json key explicit);
      assert (json key auto = json key auto_profile)
    ) ["states";"transitions";"max_token_per_marking";"max_token_in_place"];
    let report = json "multispace" auto in
    assert (json "max_local_bits" report = `Int 6);
    assert (json "peak_work_bits" report = `Int 12);
    assert (json "max_local_bits" report = json "state_variables" auto);
    assert (json "peak_work_bits" report = json "variables" auto);
    assert (json "transition" report = `String "start");
    assert (json "transfer_build_seconds" report <> `Null);
    let other_exam = Solver.run path {force with exam="ReachabilityDeadlock"} in
    assert (json "implementation" other_exam <> `String "multispace")
  );
  with_pnml (phase_net ~extra:["return", ["B",1], ["A",1]] ()) (fun path ->
    let fallback = Solver.run path force in
    assert (json "implementation" fallback <> `String "multispace");
    assert (json "enabled" (json "multispace" fallback) = `Bool false)
  )

let () =
  let module B=Robdds.Table.Make(Symbolic.V) in
  let module S=Symbolic.Make(B) in
  (* Two independent mixed updates share moving scratch axes. Compare the
     specialized image with the old lift, fire, and cofactor construction,
     including restrictions on both moving and constant output bits. *)
  let places=Array.init 8(fun p->
    let local=p mod 4 in
    Petri.{id=string_of_int p;initial=z(if local=0 then 1 else if local=2 then 3 else 0)}) in
  let transition id pre post=Petri.Arcs.transition id
    (List.map(fun p->p,Z.one)pre)(List.map(fun p->p,Z.one)post) in
  let transitions=List.init 2(fun i->
    let p=4*i and name=string_of_int i in
    [transition ("work"^name) [p;p+2] [p+1;p+3];
     transition ("return"^name) [p+1] [p];
     transition ("move"^name) [p+2] [p+3]]) |> List.concat |> Array.of_list in
  let net=Petri.{places;transitions;metadata=[]} in
  List.iter(fun (settings,shared)->
    let plan=Symbolic.prepare ~check net settings in
    (match plan with Symbolic.Reduced(_,layout,_)->assert(layout.Layout.shared_temporaries=shared)
     | Symbolic.Legacy _->assert false);
    let model=S.Compile.compile_prepared ~check ~backend:Config.Table plan net settings in
    let reached=S.Explore.explore ~check model in
    let vars=S.Model.vars model in
    let fixed_sets=[]::List.concat_map(fun v->[[v,false];[v,true]])vars in
    let fixed_sets=fixed_sets@List.map(fun v->[v,false;List.hd vars,true])(List.tl vars) in
    let mixed=ref false and relational=ref false in
    List.iter(fun fixed->
      let restrict=B.restrict_constants fixed in
      let cube=S.Arithmetic.all(List.map(fun(v,value)->B.assertvar v value)fixed) in
      let seed=B.(reached &&& cube) in
      if not(B.equals seed B.f) then begin
        let phase=S.Phase.specialize_phase ~check ~fixed ~known:(Array.make 8 None)
          ~restrict_constants:B.restrict_constants ~restrict ~keep:(fun _->true) ~seed model in
        Array.iter(fun event->
          (match S.Model.event_update event with S.Mixed _->mixed:=true | S.Local_relation _->relational:=true | S.Simple _->());
          let original=Option.get(Array.find_opt(fun old->S.Model.event_id old=S.Model.event_id event)(S.Model.events model)) in
          let lifted=B.(S.Model.initial phase &&& S.Model.event_guard event &&& cube) in
          let expected=restrict(S.Image.image ~guarded:true model original lifted) in
          let actual=S.Image.image phase event (S.Model.initial phase) in
          assert(B.equals expected actual);
          ignore(B.count_exact (S.Model.vars phase) actual))(S.Model.events phase)
      end)fixed_sets;
    if shared then assert(!mixed) else assert(!relational))
    [{config with temporaries="shared";order="bit-interleaved"},true;
     {config with temporaries="dedicated";representation="relation"},false]

let monotone_net ?(pairs=false) ?(distinguished=false) size =
  let names=List.concat_map(fun i->
    let prefix="Node"^string_of_int i in
    [prefix^"Ready",1;prefix^"Inserted",0] @
    List.filter_map(fun j->if i=j then None else Some(prefix^"Channel"^string_of_int j,0))
      (List.init size Fun.id))(List.init size Fun.id) @ ["Budget",1;"Failures",0;"Inserted",0] in
  let places=Array.of_list(List.map(fun(id,tokens)->Petri.{id;initial=z tokens})names) in
  let index=Hashtbl.create 32 in
  Array.iteri(fun i(p:Petri.place)->Hashtbl.add index p.id i)places;
  let tr id pre post=Petri.Arcs.transition id
    (List.map(fun(p,w)->Hashtbl.find index p,z w)pre)(List.map(fun(p,w)->Hashtbl.find index p,z w)post) in
  let name i suffix="Node"^string_of_int i^suffix in
  let transitions=List.concat_map(fun i->
    let ready=name i "Ready" and inserted=name i "Inserted" in
    tr (name i "Direct") [ready,1] [inserted,1;"Inserted",1] ::
    List.concat_map(fun j->if i=j then [] else
      let peer=name j "Inserted" and channel=name i ("Channel"^string_of_int j) in
      [tr (name i ("Send"^string_of_int j)) [ready,1;peer,1] [channel,1;peer,1];
       tr (name i ("Finish"^string_of_int j)) [channel,1] [inserted,1;"Inserted",1];
       tr (name i ("Retry"^string_of_int j)) [channel,1;"Budget",1] [ready,1;"Failures",1]])(List.init size Fun.id))
    (List.init size Fun.id) in
  let simultaneous=if not pairs then [] else List.concat_map(fun i->
    List.init (size-i-1)(fun offset->let j=i+offset+1 in
      tr (name i ("Pair"^string_of_int j))
        [name i "Ready",1;name j "Ready",1]
        [name i "Inserted",1;name j "Inserted",1;"Inserted",2]))(List.init size Fun.id) in
  let special=if not distinguished then [] else
    [tr "SpecialDirect" [name (size-1) "Ready",1] [name (size-1) "Inserted",1;"Inserted",1]] in
  let transitions=Array.of_list(transitions@simultaneous@special) in
  Petri.{places;transitions;metadata=[]}

let () =
  let module B=Robdds.Table.Make(Symbolic.V) in
  let module M=Monotone_space.Make(B) in
  (* Reproduce the scarce late-phase credit with a deterministic clock.
     Discovery is productive, compaction and population spend their shares
     unsuccessfully, and none of the first transitive probes completes. *)
  let time=ref 0. and shared=ref 60.7 and materialization_estimate=ref 1. in
  let budgets,proof,application,_,compaction,population,_,renew,_=
    M.phase_budget ~now:(fun()-> !time) ~check ~auxiliary_remaining:shared
      ~materialization_estimate ~available:60.7 ~backlog:7 ~may_cross:true in
  let field key=List.assoc ("phase_auxiliary_"^key) (budgets ()) in
  let number key=Yojson.Safe.Util.to_float(field key) in
  let spend seconds ~check =
    let target= !time+.seconds in
    while !time<target do time:=min target (!time+.0.001);check() done in
  for _=1 to 39 do
    assert(proof(spend 0.12));renew `Proof
  done;
  for _=1 to 20 do ignore(compaction(spend 10.)) done;
  for _=1 to 20 do ignore(population(spend 10.)) done;
  assert(number "preprocessing_spent"<=number "preprocessing_quota"+.0.01);
  assert(number "application_remaining">=number "application_quota"-.0.01);
  assert(field "transitive_untried"=`Int 39);
  let entered=ref 0 in
  for i=1 to 39 do
    assert(not(application ~retry:false (fun ~check->incr entered;spend 2. ~check)));
    if i=1 then assert(application ~retry:true (spend 4.))
  done;
  assert(!entered=39);
  assert(field "transitive_untried"=`Int 0);
  assert(field "transitive_first_attempts"=`Int 39);
  (* Retry can borrow unused phase credit even without a single reward for
     a successful application. The global and per-phase limits still hold. *)
  assert(application ~retry:true (spend 0.1));
  assert(number "phase_spent"<=number "phase_hard_limit"+.0.01);
  assert(!shared>=0.);
  assert(number "phase_quota"+.number "phase_renewed"<=number "phase_limit"+.0.01)

let () =
  let module B=Robdds.Table.Make(Symbolic.V) in
  let module M=Monotone_space.Make(B) in
  let net=monotone_net 4 in
  let config={config with multispace="force";auto_strat=true;strategy="block-delta"} in
  let global=Symbolic.prepare ~check ~marking_certificates:true net config in
  let families=Symmetry.detect_coupled ~check ~observed:(Array.make(Array.length net.places)false)net in
  let plan=Option.get(Monotone_space.prepare ~check ~families net config global) in
  assert(Array.length plan.family=4);
  let graph=Explicit.explore ~bound:(z 10) net in
  let published=ref [] in
  let history=ref [] in
  let progress _ fields=match List.assoc_opt "phase_auxiliary_history" fields with
    | Some(`List entries)->history:=entries
    | _->() in
  let result=M.solve ~check ~progress ~backend:Config.Table
    ~on_states_complete:(fun n->published:=n::!published)
    ~known_max_tokens:None ~known_max_place:None global net config plan in
  assert(!published=[result.states]);
  assert(List.length !history=result.phases);
  assert(List.for_all(fun entry->json "step" entry=`String "complete" &&
    json "phase_auxiliary_proved" entry<>`Null &&
    json "phase_auxiliary_proof_quota" entry<>`Null &&
    json "phase_auxiliary_application_quota" entry<>`Null)!history);
  let remaining=ref (config.timeout*.0.15) in
  List.iter(fun entry->
    let number field=Yojson.Safe.Util.to_float (json field entry) in
    let quota=number "phase_auxiliary_phase_quota" in
    let limit=number "phase_auxiliary_phase_limit" in
    let hard_limit=number "phase_auxiliary_phase_hard_limit" in
    let renewed=number "phase_auxiliary_phase_renewed" in
    let left=number "phase_auxiliary_shared_budget_remaining" in
    assert(quota+.renewed<=limit+.0.001);
    assert(limit<=hard_limit);
    assert(left<= !remaining && left>=0.);
    assert(number "phase_auxiliary_phase_extension_seconds"<=renewed);
    remaining:=left)!history;
  assert(Z.equal result.states(z(Array.length graph.states)));
  assert(Z.equal result.transitions(z(Array.fold_left(fun count es->count+List.length es)0 graph.edges)));
  assert(Z.equal result.max_tokens(Array.fold_left(fun maximum marking->Z.max maximum(Array.fold_left Z.add Z.zero marking))Z.zero graph.states));
  assert(Z.equal result.max_place(Array.fold_left(fun maximum marking->Array.fold_left Z.max maximum marking)Z.zero graph.states));
  assert(result.phases>1 && result.peak_bits<Z.to_int(Symbolic.required_variables global));
  (* The same engine also covers several irreversible individual controls. *)
  let plan=Option.get(Monotone_space.prepare ~check ~families:[] net config global) in
  let result=M.solve ~check ~progress:(fun _ _->()) ~backend:Config.Table
    ~known_max_tokens:None ~known_max_place:None global net config plan in
  assert(Z.equal result.states(z(Array.length graph.states)));
  assert(Z.equal result.transitions(z(Array.fold_left(fun count es->count+List.length es)0 graph.edges)));
  (* Relational transfers, simultaneous progress and a distinguished member
     must preserve both state multiplicity and original firing multiplicity. *)
  let net=monotone_net ~pairs:true ~distinguished:true 4 in
  let config={config with representation="relation"} in
  let global=Symbolic.prepare ~check ~marking_certificates:true net config in
  let families=Symmetry.detect_coupled ~check ~observed:(Array.make(Array.length net.places)false)net in
  let plan=Option.get(Monotone_space.prepare ~check ~families net config global) in
  assert(Array.length plan.family=3);
  let graph=Explicit.explore ~bound:(z 10) net in
  let result=M.solve ~check ~progress:(fun _ _->()) ~backend:Config.Table
    ~known_max_tokens:None ~known_max_place:None global net config plan in
  assert(Z.equal result.states(z(Array.length graph.states)));
  assert(Z.equal result.transitions(z(Array.fold_left(fun count es->count+List.length es)0 graph.edges)));
  assert(Z.equal result.max_tokens(Array.fold_left(fun maximum marking->Z.max maximum(Array.fold_left Z.add Z.zero marking))Z.zero graph.states));
  assert(Z.equal result.max_place(Array.fold_left(fun maximum marking->Array.fold_left Z.max maximum marking)Z.zero graph.states));
  with_pnml net (fun path->
    let response=Solver.run path config in
    assert(json "implementation" response=`String "monotone_multispace");
    assert(json "states" response=`String(Z.to_string result.states));
    assert(json "transitions" response=`String(Z.to_string result.transitions)))

let () =
  let module B=Robdds.Table.Make(Symbolic.V) in
  let module M=Monotone_space.Make(B) in
  (* The global supply is three. A phase crossing consumes some of it;
     the incoming correlated markings certify the remaining local bound. *)
  List.iter(fun consumed->
    let places=Array.of_list(List.map(fun(id,tokens)->Petri.{id;initial=z tokens})
      ["A",1;"B",0;"C",1;"D",0;"x",3;"y",0;"spent",0]) in
    let tr id pre post=Petri.Arcs.transition id
      (List.map(fun(p,w)->p,z w)pre)(List.map(fun(p,w)->p,z w)post) in
    let transitions=[|tr "load-before" [0,1;4,1] [0,1;5,1];
      tr "unload-before" [0,1;5,1] [0,1;4,1];
      tr "cross" [0,1;4,consumed] [1,1;6,consumed];
      tr "load-after" [1,1;4,1] [1,1;5,1];
      tr "unload-after" [1,1;5,1] [1,1;4,1];
      tr "advance" [2,1] [3,1]|] in
    let net=Petri.{places;transitions;metadata=[]} in
    let config={config with multispace="force";auto_strat=true;strategy="block-delta"} in
    let global=Symbolic.prepare ~check ~marking_certificates:true net config in
    let plan=Option.get(Monotone_space.prepare ~check ~families:[] net config global) in
    let removed=ref 0 in
    let progress _ fields=match List.assoc_opt "phase_bound_bits_removed" fields with
      | Some(`Int n)->removed:=max !removed n
      | _->() in
    let result=M.solve ~check ~progress ~backend:Config.Table
      ~known_max_tokens:None ~known_max_place:None global net config plan in
    let graph=Explicit.explore ~bound:(z 10) net in
    assert(Z.equal result.states(z(Array.length graph.states)));
    assert(Z.equal result.transitions(z(Array.fold_left(fun count es->count+List.length es)0 graph.edges)));
    if consumed=2 then assert(!removed>0)) [1;2]

let () =
  let module B=Robdds.Table.Make(Symbolic.V) in
  let module M=Monotone_space.Make(B) in
  let places=Array.of_list(List.map(fun(id,tokens)->Petri.{id;initial=z tokens})
    ["A",1;"B",0;"C",1;"D",0;"fuel1",2;"fuel2",2;"output",0]) in
  let tr id pre post=Petri.Arcs.transition id
    (List.map(fun(p,w)->p,z w)pre)(List.map(fun(p,w)->p,z w)post) in
  let transitions=[|tr "start" [0,1] [1,1];tr "advance" [2,1] [3,1];
    tr "produce1" [1,1;4,1] [1,1;6,1];tr "discard1" [1,1;4,1] [1,1];
    tr "produce2" [1,1;5,1] [1,1;6,1];tr "discard2" [1,1;5,1] [1,1]|] in
  let net=Petri.{places;transitions;metadata=[]} in
  let config={config with multispace="force";auto_strat=true;strategy="block-delta"} in
  let global=Symbolic.prepare ~check ~marking_certificates:true net config in
  let plan=Option.get(Monotone_space.prepare ~check ~families:[] net config global) in
  let components=ref 0 in
  let progress _ fields=match List.assoc_opt "phase_components" fields with
    | Some(`Int n)->components:=max !components n|_->() in
  let result=M.solve ~check ~progress ~backend:Config.Table
    ~known_max_tokens:None ~known_max_place:None global net config plan in
  let graph=Explicit.explore ~bound:(z 10) net in
  assert(!components>=2);
  assert(Z.equal result.states(z(Array.length graph.states)));
  assert(Z.equal result.transitions(z(Array.fold_left(fun count es->count+List.length es)0 graph.edges)))

let () =
  let module B=Robdds.Table.Make(Symbolic.V) in
  let module M=Monotone_space.Make(B) in
  (* The output is determined by the two fuel counters only before the
     second control advances. Afterward discard events break the equation. *)
  let places=Array.of_list(List.map(fun(id,tokens)->Petri.{id;initial=z tokens})
    ["A",1;"B",0;"C",1;"D",0;"fuel1",2;"fuel2",2;"output",0]) in
  let tr id pre post=Petri.Arcs.transition id
    (List.map(fun(p,w)->p,z w)pre)(List.map(fun(p,w)->p,z w)post) in
  let transitions=[|tr "start" [0,1] [1,1];tr "advance" [2,1] [3,1];
    tr "produce1" [2,1;4,1] [2,1;6,1];tr "discard1" [3,1;4,1] [3,1];
    tr "produce2" [2,1;5,1] [2,1;6,1];tr "discard2" [3,1;5,1] [3,1]|] in
  let net=Petri.{places;transitions;metadata=[]} in
  let config={config with multispace="force";auto_strat=true;strategy="block-delta"} in
  let global=Symbolic.prepare ~check ~marking_certificates:true net config in
  let plan=Option.get(Monotone_space.prepare ~check ~families:[] net config global) in
  let removed=ref 0 in
  let progress _ fields=match List.assoc_opt "phase_affine_bits_removed" fields with
    | Some(`Int n)->removed:=max !removed n|_->() in
  let result=M.solve ~check ~progress ~backend:Config.Table
    ~known_max_tokens:None ~known_max_place:None global net config plan in
  let graph=Explicit.explore ~bound:(z 10) net in
  assert(!removed>0);
  assert(Z.equal result.states(z(Array.length graph.states)));
  assert(Z.equal result.transitions(z(Array.fold_left(fun count es->count+List.length es)0 graph.edges)));
  assert(Z.equal result.max_tokens(Array.fold_left(fun maximum marking->Z.max maximum(Array.fold_left Z.add Z.zero marking))Z.zero graph.states));
  assert(Z.equal result.max_place(Array.fold_left(fun maximum marking->Array.fold_left Z.max maximum marking)Z.zero graph.states))

let () =
  (* A certified marking bound learned before compilation is available to
     both field sizing and guard exclusion, in the same examination. *)
  let net=Petri.{places=[|{id="left";initial=Z.one};{id="right";initial=Z.one}|];
    transitions=[|Petri.Arcs.transition "forward" [0,Z.one] [1,Z.one];
      Petri.Arcs.transition "back" [1,Z.one] [0,Z.one];
      Petri.Arcs.transition "never" [0,z 2;1,z 2] []|];metadata=[]} in
  let sum=Marking_facts.{terms=[0,Z.one;1,Z.one];limit=z 2;exact=false} in
  let reduction=Reduction.analyze ~check ~marking_certificates:false ~certified_sums:[sum] net config in
  assert(List.mem sum (Reduction.marking_sums reduction));
  assert((Reduction.disabled_transitions reduction).(2));
  assert(Array.for_all(fun bound->Z.leq bound (z 2))(Reduction.bounds reduction))

let () =
  let module B=Robdds.Table.Make(Symbolic.V) in
  let module S=Symbolic.Make(B) in
  (* Two independent local automata have correlated entries. Each uses four
     Boolean coordinates but has only four reachable local markings.
     Closing the projections independently must retain the entry correlation. *)
  let places=Array.init 8 (fun p->Petri.{id=string_of_int p;initial=Z.zero}) in
  let tr id pre post=Petri.Arcs.transition id
    (List.map(fun p->p,Z.one)pre)(List.map(fun p->p,Z.one)post) in
  let transitions=Array.of_list(List.concat_map(fun i->
    [tr ("first"^string_of_int i) [i;i+2] [i+1;i+2];
     tr ("second"^string_of_int i) [i+1;i+2] [i+1;i+3]]) [0;4]) in
  let net=Petri.{places;transitions;metadata=[]} in
  let global=Symbolic.Legacy(Symbolic.bounded_binary(Array.make 8 Z.one)) in
  let model=S.Compile.compile_prepared ~check ~backend:Config.Table global net config in
  let values a b=[|1-a;a;1-b;b|] in
  let entry a b c d=S.Model.marking model (Array.map z(Array.append(values a b)(values c d))) in
  let seed=B.(entry 0 0 0 1 ||| entry 0 1 0 0) in
  let local=S.Phase.specialize_phase ~check ~fixed:[] ~known:(Array.make 8 None)
    ~restrict:Fun.id ~keep:(fun _->true) ~seed model in
  assert(S.Model.phase_component_count local=2);
  let expected=S.Explore.explore ~check local in
  let run budget=S.Phase.explore_phase_auxiliary ~check ~budget ~intersects:B.intersects
    ~on_round:ignore local in
  let result=run(fun f->f ~check;true) in
  assert(B.equals expected (result.restore ()));
  assert(B.count_exact result.compact_vars result.compact_root="6");
  assert(List.length result.compact_vars=4);
  assert(List.assoc "phase_auxiliary_proved" result.auxiliary_details=`Int 2);
  assert(List.assoc "phase_auxiliary_cache_hits" result.auxiliary_details=`Int 1);
  assert(List.assoc "phase_auxiliary_absorbing_states" result.auxiliary_details=`Int 4);
  let attempts=ref 0 in
  let partial=run(fun f->incr attempts;if !attempts=1 then (f ~check;true) else false) in
  assert(B.equals expected (partial.restore ()));
  assert(List.assoc "phase_auxiliary_proved" partial.auxiliary_details=`Int 1);
  let fallback=run(fun _->false) in
  assert(B.equals expected (fallback.restore ()));
  (* Abandoning the BDD application leaves the proof available to the
     symmetric component and the original component to symbolic closure. *)
  let applications=ref 0 in
  let result=S.Phase.explore_phase_auxiliary ~check ~budget:(fun f->f ~check;true)
    ~application_budget:(fun f->incr applications;if !applications=1 then false else (f ~check;true))
    ~intersects:B.intersects ~on_round:ignore local in
  assert(B.equals expected (result.restore ()));
  assert(List.assoc "phase_auxiliary_certificates" result.auxiliary_details=`Int 2);
  assert(List.assoc "phase_auxiliary_cache_hits" result.auxiliary_details=`Int 1);
  assert(List.assoc "phase_auxiliary_application_abandoned" result.auxiliary_details=`Int 1);
  assert(List.assoc "phase_auxiliary_application_skipped" result.auxiliary_details=`Int 1)

let () =
  let module B=Robdds.Table.Make(Symbolic.V) in
  let module S=Symbolic.Make(B) in
  (* Independent components share two additive outputs. Different paths
     to the same local marking contribute different amounts, and the
     correlated entry counters are already nonzero. *)
  let places=Array.init 14(fun p->Petri.{id=string_of_int p;
    initial=z(if p=12 then 1 else if p=13 then 2 else if p mod 2=0 then 1 else 0)}) in
  let transitions=List.concat_map(fun offset->
    List.init 3(fun stage->
      let p=offset+2*stage in
      let previous=if stage=0 then [] else [p-1,Z.one] in
      let pre=(p,Z.one)::previous and post=(p+1,Z.one)::previous in
      List.mapi(fun i extra->Petri.Arcs.transition (Printf.sprintf "%d-%d-%d" offset stage i)
        pre (post@extra)) [[];[12,z(stage+1)];[13,Z.one]]) |> List.concat)[0;6] |> Array.of_list in
  let net=Petri.{places;transitions;metadata=[]} in
  let config={config with auto_strat=true;strategy="block-delta"} in
  let global=Symbolic.prepare ~check ~certified_bounds:["12",z 13;"13",z 8] net config in
  let model=S.Compile.compile_prepared ~check ~backend:Config.Table global net config in
  let entry offset counter=
    let m=Petri.initial net in
    m.(offset)<-Z.zero;m.(offset+1)<-Z.one;
    m.(counter)<-Z.succ m.(counter);S.Model.marking model m in
  let seed=B.(entry 0 12 ||| entry 6 13) in
  let local=S.Phase.specialize_phase ~check ~fixed:[] ~known:(Array.make 14 None)
    ~restrict:Fun.id ~keep:(fun _->true) ~seed model in
  assert(S.Model.phase_component_count local=2);
  let expected=S.Explore.explore ~check local in
  let snapshots=ref [] in
  let run budget=S.Phase.explore_phase_auxiliary ~check ~budget ~intersects:B.intersects
    ~on_round:ignore ~on_auxiliary:(fun step fields->snapshots:=(step,fields)::!snapshots) local in
  let result=run(fun f->f ~check;true) in
  assert(B.equals expected (result.restore ()));
  assert(List.assoc "phase_auxiliary_weighted_components" result.auxiliary_details=`Int 2);
  assert(List.assoc "phase_auxiliary_factored_applications" result.auxiliary_details=`Int 2);
  assert(List.assoc "phase_auxiliary_peak_counter_slices" result.auxiliary_details>`Int 1);
  assert(List.assoc "phase_auxiliary_cache_hits" result.auxiliary_details=`Int 1);
  assert(List.assoc "phase_auxiliary_shared_counters" result.auxiliary_details=`List[`String "12";`String "13"]);
  assert(List.length result.compact_vars<List.length(S.Model.vars local));
  assert(B.count_exact result.compact_vars result.compact_root=B.count_exact(S.Model.vars local)expected);
  let guard=B.((S.Model.token_bits local 1).(0) &&& (S.Model.token_bits local 12).(0)) in
  assert(B.count_exact result.compact_vars B.(result.compact_root &&& result.translate guard)=
    B.count_exact(S.Model.vars local) B.(expected &&& guard));
  let attempts=ref 0 in
  let partial=run(fun f->incr attempts;if !attempts=1 then (f ~check;true) else false) in
  assert(B.equals expected (partial.restore ()));
  assert(List.length partial.compact_vars<List.length(S.Model.vars local));
  assert(B.count_exact partial.compact_vars partial.compact_root=B.count_exact(S.Model.vars local)expected);
  assert(List.exists(fun(step,fields)->step="fallback" &&
    List.assoc "phase_auxiliary_weighted_components" fields=`Int 1)!snapshots);
  (* Even if the final deadline check expires, a finished job is valid.
     Interrupt a second run inside the first application to verify that
     its committed target images survive resumption. *)
  let ticks=ref 0 and probes=ref 0 in
  let baseline=S.Phase.explore_phase_auxiliary ~check ~budget:(fun f->f ~check;true)
    ~application_budget:(fun f->incr probes;
      f ~check:(fun()->if !probes=1 then incr ticks);true)
    ~intersects:B.intersects ~on_round:ignore local in
  assert(B.equals expected (baseline.restore ()));
  let applications=ref 0 and proofs=ref 0 and successes=ref 0 in
  let interrupt f =
    let remaining=ref (!ticks-5) in
    let exception Expired in
    try f ~check:(fun()->decr remaining;if !remaining<=0 then raise Expired);true
    with Expired->false in
  let result=S.Phase.explore_phase_auxiliary ~check ~budget:(fun f->f ~check;true)
    ~application_budget:(fun f->incr applications;if !applications=1 then interrupt f else (f ~check;true))
    ~retry_application_budget:(fun f->assert(!successes=0);f ~check;true)
    ~renew_budget:(function `Proof->incr proofs | `Application (gain,_)->assert(gain>0.);incr successes | `Compaction _ | `Population _->())
    ~intersects:B.intersects ~on_round:ignore local in
  assert(!proofs=2 && !successes=2);
  assert(B.equals expected (result.restore ()));
  assert(B.count_exact result.compact_vars result.compact_root=B.count_exact(S.Model.vars local)expected);
  assert(List.assoc "phase_auxiliary_application_retries" result.auxiliary_details=`Int 1);
  assert(List.assoc "phase_auxiliary_resumed_jobs" result.auxiliary_details=`Int 1);
  assert(List.assoc "phase_auxiliary_application_expired" result.auxiliary_details=`Int 1);
  assert(List.assoc "phase_auxiliary_application_abandoned" result.auxiliary_details=`Int 0);
  assert(List.assoc "phase_auxiliary_weighted_components" result.auxiliary_details=`Int 2);
  assert(List.assoc "phase_auxiliary_fallback_components" result.auxiliary_details=`Int 0);
  let applications=ref 0 in
  let partial=S.Phase.explore_phase_auxiliary ~check ~budget:(fun f->f ~check;true)
    ~application_budget:(fun f->incr applications;if !applications=1 then interrupt f else false)
    ~intersects:B.intersects ~on_round:ignore local in
  assert(List.assoc "phase_auxiliary_partial_jobs" partial.auxiliary_details=`Int 1);
  assert(List.assoc "phase_auxiliary_retained_images" partial.auxiliary_details>`Int 0);
  assert(List.assoc "phase_auxiliary_compact_fallback_closed" partial.auxiliary_details=`Int 1);
  assert(B.equals expected (partial.restore ()));
  assert(B.count_exact partial.compact_vars partial.compact_root=B.count_exact(S.Model.vars local)expected);
  let compact_only=S.Phase.explore_phase_auxiliary ~check ~budget:(fun f->f ~check;true)
    ~application_budget:(fun _->false) ~compaction_budget:(fun f->f ~check;true)
    ~intersects:B.intersects ~on_round:ignore local in
  assert(List.assoc "phase_auxiliary_compaction_only" compact_only.auxiliary_details=`Int 2);
  assert(List.assoc "phase_auxiliary_compact_fallback_closed" compact_only.auxiliary_details=`Int 2);
  assert(List.length compact_only.compact_vars<List.length(S.Model.vars local));
  assert(B.equals expected (compact_only.restore ()));
  assert(B.count_exact compact_only.compact_vars compact_only.compact_root=B.count_exact(S.Model.vars local)expected);
  let recodings=ref 0 and granted=ref false in
  let renewed=S.Phase.explore_phase_auxiliary ~check ~budget:(fun f->f ~check;true)
    ~application_budget:(fun f->if !granted then (f ~check;true) else false)
    ~compaction_budget:(fun f->incr recodings;if !recodings=1 then(f ~check;true)else false)
    ~on_compact_closure:(fun _->granted:=true)
    ~intersects:B.intersects ~on_round:ignore local in
  assert(!granted);
  assert(List.assoc "phase_auxiliary_post_compact_attempts" renewed.auxiliary_details=`Int 1);
  assert(B.equals expected (renewed.restore ()));
  let rollback=S.Phase.explore_phase_auxiliary ~check ~budget:(fun f->f ~check;true)
    ~materialization_budget:(fun f->f ~check;false)
    ~intersects:B.intersects ~on_round:ignore local in
  assert(B.equals expected (rollback.restore ()));
  assert(B.count_exact rollback.compact_vars rollback.compact_root=B.count_exact(S.Model.vars local)expected);
  assert(List.assoc "phase_auxiliary_factorization_rolled_back" rollback.auxiliary_details=`Int 2);
  assert(List.assoc "phase_auxiliary_proved" rollback.auxiliary_details=`Int 0);
  assert(List.assoc "phase_auxiliary_fallback_components" rollback.auxiliary_details=`Int 2)

let () =
  let module B=Robdds.Table.Make(Symbolic.V) in
  let module S=Symbolic.Make(B) in
  (* The two read-only mode places share an encoded field. They remain
     separate Petri components and their entry correlations stay intact. *)
  let places=Array.init 6(fun p->Petri.{id=string_of_int p;
    initial=z(if List.mem p [0;2;4] then 1 else 0)}) in
  let tr id pre post=Petri.Arcs.transition id
    (List.map(fun p->p,Z.one)pre)(List.map(fun p->p,Z.one)post) in
  let net=Petri.{places;transitions=[|
    tr "swap" [0] [1];tr "swap_back" [1] [0];
    tr "left" [0;2] [0;3];tr "right" [1;4] [1;5]|];metadata=[]} in
  let config={config with auto_strat=true;strategy="block-delta"} in
  let mode=Marking_facts.{terms=[0,Z.one;1,Z.one];limit=Z.one;exact=true} in
  let plan=Symbolic.prepare ~check ~certified_sums:[mode] net config in
  let model=S.Compile.compile_prepared ~check ~backend:Config.Table plan net config in
  let seed=B.(S.Model.marking model (Array.map z [|1;0;1;0;1;0|]) |||
    S.Model.marking model (Array.map z [|0;1;1;0;1;0|])) in
  let local=S.Phase.specialize_phase ~check ~fixed:[] ~known:(Array.make 6 None)
    ~restrict:Fun.id ~keep:(fun id->id="left" || id="right") ~seed model in
  assert(S.Model.phase_component_count local=2);
  let expected=S.Explore.explore ~check local in
  let proofs=ref 0 in
  let result=S.Phase.explore_phase_auxiliary ~check ~budget:(fun f->f ~check;true)
    ~application_budget:(fun f->assert(!proofs=2);f ~check;true)
    ~renew_budget:(function `Proof->incr proofs | `Application _ | `Compaction _ | `Population _->())
    ~intersects:B.intersects ~on_round:ignore local in
  assert(List.assoc "phase_auxiliary_shared_read_only_bits" result.auxiliary_details>`Int 0);
  assert(List.assoc "phase_auxiliary_independent_components" result.auxiliary_details=`Int 2);
  assert(List.assoc "phase_auxiliary_proved" result.auxiliary_details=`Int 2);
  assert(B.equals expected (result.restore ()));
  assert(B.count_exact result.compact_vars result.compact_root="4")

let () =
  let module B=Robdds.Table.Make(Symbolic.V) in
  let module S=Symbolic.Make(B) in
  (* Two components write distinct places of one exclusive group and add
     to the same counter. Merge their small overlapping encoded supports. *)
  let places=Array.init 5(fun p->Petri.{id=string_of_int p;
    initial=(if p=0 then Z.one else Z.zero)}) in
  let tr id a b=Petri.Arcs.transition id [a,Z.one] [b,Z.one] in
  let increment id a b=Petri.Arcs.transition id [a,Z.one] [b,Z.one;4,Z.one] in
  let net=Petri.{places;transitions=[|
    tr "left" 0 1;increment "left_inc" 0 1;
    tr "right" 2 3;increment "right_inc" 2 3;tr "cross" 1 2|];metadata=[]} in
  let config={config with auto_strat=true;strategy="block-delta"} in
  let sum=Marking_facts.{terms=List.init 4(fun p->p,Z.one);limit=Z.one;exact=true} in
  let plan=Symbolic.prepare ~check ~certified_sums:[sum] ~certified_bounds:["4",z 2] net config in
  let model=S.Compile.compile_prepared ~check ~backend:Config.Table plan net config in
  let seed=B.(S.Model.marking model (Array.map z [|1;0;0;0;0|]) |||
    S.Model.marking model (Array.map z [|0;0;1;0;0|])) in
  let local=S.Phase.specialize_phase ~check ~fixed:[] ~known:(Array.make 5 None)
    ~restrict:Fun.id ~keep:(fun id->id<>"cross") ~seed model in
  assert(S.Model.phase_component_count local=2);
  let expected=S.Explore.explore ~check local in
  let proofs=ref 0 in
  let result=S.Phase.explore_phase_auxiliary ~check ~budget:(fun f->f ~check;true)
    ~application_budget:(fun f->assert(!proofs=1);f ~check;true)
    ~renew_budget:(function `Proof->incr proofs | `Application _ | `Compaction _ | `Population _->())
    ~intersects:B.intersects ~on_round:ignore local in
  assert(List.assoc "phase_auxiliary_merged_components" result.auxiliary_details=`Int 1);
  assert(List.assoc "phase_auxiliary_independent_components" result.auxiliary_details=`Int 1);
  assert(List.assoc "phase_auxiliary_factored_applications" result.auxiliary_details=`Int 1);
  assert(List.assoc "phase_auxiliary_proved" result.auxiliary_details=`Int 1);
  assert(B.equals expected (result.restore ()));
  assert(B.count_exact result.compact_vars result.compact_root="6");
  let attempts=ref 0 in
  let split=S.Phase.explore_phase_auxiliary ~check
    ~budget:(fun f->incr attempts;if !attempts=1 then false else (f ~check;true))
    ~intersects:B.intersects ~on_round:ignore local in
  assert(List.assoc "phase_auxiliary_proved" split.auxiliary_details=`Int 2);
  assert(B.equals expected (split.restore ()));
  assert(B.count_exact split.compact_vars split.compact_root="6")

let () =
  let module B=Robdds.Table.Make(Symbolic.V) in
  let module S=Symbolic.Make(B) in
  (* Three symmetric one-token processes add to a shared counter. An entry
     population with one finished process contains all three permutations,
     but it is not a Cartesian product of the three local projections. *)
  let size=3 in
  let counter=2*size in
  let start i=2*i+(i mod 2) and finish i=2*i+1-(i mod 2) in
  let places=Array.init(counter+1)(fun p->Petri.{id=string_of_int p;
    initial=z(if p<counter && p=start(p/2) then 1 else 0)}) in
  let transitions=List.init size(fun i->
    let a=start i and b=finish i in
    [Petri.Arcs.transition ("move"^string_of_int i) [a,Z.one] [b,Z.one];
     Petri.Arcs.transition ("increment"^string_of_int i) [a,Z.one] [b,Z.one;counter,Z.one]])
    |>List.concat|>Array.of_list in
  let net=Petri.{places;transitions;metadata=[]} in
  let config={config with auto_strat=true;strategy="block-delta";order="pnml"} in
  let plan=Symbolic.prepare ~check ~certified_bounds:[string_of_int counter,z size] net config in
  let model=S.Compile.compile_prepared ~check ~backend:Config.Table plan net config in
  let marking finished count=
    S.Model.marking model (Array.init(counter+1)(fun p->
      if p=counter then z count else
      z(if (p=finish(p/2))=List.mem (p/2) finished then 1 else 0))) in
  let permutation=Array.init(counter+1)(fun p->
    if p=counter then p else
    let next=(p/2+1) mod size in
    if p=start(p/2) then start next else finish next) in
  let run ?(model=model) ?population_budget seed =
    let local=S.Phase.specialize_phase ~check ~fixed:[] ~known:(Array.make(counter+1)None)
      ~restrict:Fun.id ~keep:(fun _->true) ~seed model in
    assert(S.Model.phase_component_count local=size);
    let expected=S.Explore.explore ~check local in
    let result=S.Phase.explore_phase_auxiliary ~check ~budget:(fun f->f ~check;true)
      ?population_budget ~phase_symmetries:[permutation] ~and_exists_many:B.and_exists_many
      ~intersects:B.intersects ~on_round:ignore local in
    assert(B.equals expected (result.restore ()));
    assert(B.count_exact result.compact_vars result.compact_root=B.count_exact(S.Model.vars local)expected);
    result.auxiliary_details in
  let product=run(marking [] 0) in
  assert(List.assoc "phase_auxiliary_permutation_hits" product=`Int 2);
  assert(List.assoc "phase_auxiliary_symmetry_members" product=`Int 3);
  assert(List.assoc "phase_auxiliary_weighted_components" product=`Int 3);
  let seed=B.disj(List.init size(fun i->marking [i] 1)) in
  let histogram=run seed in
  assert(List.assoc "phase_auxiliary_symmetry_members" histogram=`Int 3);
  assert(List.assoc "phase_auxiliary_symmetry_orbits" histogram=`Int 1);
  let shared_seed=B.(seed ||| disj(List.init size(fun i->marking [i] 0))) in
  let shared=run shared_seed in
  assert(List.assoc "phase_auxiliary_symmetry_orbits" shared=`Int 1);
  assert(List.assoc "phase_auxiliary_shared_orbits" shared=`Int 1);
  (* Reject an incomplete orbit, even when all local projections coincide.
     A symmetric quotient must not introduce the missing labelled states. *)
  let incomplete=run B.(seed ||| marking [0;1] 0) in
  assert(List.assoc "phase_auxiliary_symmetry_attempts" incomplete=`Int 1);
  assert(List.assoc "phase_auxiliary_symmetry_members" incomplete=`Int 0);
  (* Interrupt a population after it has emitted some labelled images.
     Every member remains eligible for the faster transitive certificate. *)
  let ticks=ref 0 in
  ignore(run ~population_budget:(fun f->f ~check:(fun()->incr ticks);true) shared_seed);
  let attempts=ref 0 in
  let interrupted=run ~population_budget:(fun f->
    incr attempts;
    if !attempts>1 then false else
    let left=ref (!ticks-10) in
    let exception Expired in
    try f ~check:(fun()->decr left;if !left<=0 then raise Expired);true with Expired->false) shared_seed in
  assert(List.assoc "phase_auxiliary_population_partial_fallbacks" interrupted=`Int 1);
  assert(List.assoc "phase_auxiliary_population_retry_certificates" interrupted=`Int size);
  assert(List.assoc "phase_auxiliary_proved" interrupted=`Int size);
  assert(List.assoc "phase_auxiliary_compact_fallback_closed" interrupted=`Int 0);
  (* Memory pressure aborts the optional quotient but leaves the exact
     transitive certificates available for the same graph. *)
  let limited=S.Compile.compile_prepared ~check ~backend:Config.Table plan net {config with memory="1KiB"} in
  let under_pressure=run ~model:limited shared_seed in
  assert(List.assoc "phase_auxiliary_population_memory_stops" under_pressure=`Int 1);
  assert(List.assoc "phase_auxiliary_proved" under_pressure=`Int size)

let () =
  let module B=Robdds.Table.Make(Symbolic.V) in
  let module S=Symbolic.Make(B) in
  (* The dense coordinates are installed before any population attempt.
     An unsuccessful large population probe splits into smaller complete
     orbits, each of which is evaluated directly on those coordinates. *)
  let size=6 in
  let places=Array.init(4*size)(fun p->Petri.{id=string_of_int p;
    initial=z(if p mod 2=0 then 1 else 0)}) in
  let tr id pre post=Petri.Arcs.transition id
    (List.map(fun p->p,Z.one)pre)(List.map(fun p->p,Z.one)post) in
  let transitions=List.init size(fun i->
    let a=4*i in
    [tr ("begin"^string_of_int i) [a;a+2] [a+1;a+2];
     tr ("finish"^string_of_int i) [a+1;a+2] [a+1;a+3]])
    |>List.concat|>Array.of_list in
  let net=Petri.{places;transitions;metadata=[]} in
  let plan=Symbolic.Legacy(Symbolic.bounded_binary(Array.make(4*size)Z.one)) in
  let model=S.Compile.compile_prepared ~check ~backend:Config.Table plan net config in
  let seed=B.disj(List.init size(fun chosen->
    S.Model.marking model (Array.init(4*size)(fun p->
      z(if p/4=chosen then (if p mod 4=1 || p mod 4=2 then 1 else 0)
        else if p mod 2=0 then 1 else 0))))) in
  let local=S.Phase.specialize_phase ~check ~fixed:[] ~known:(Array.make(4*size)None)
    ~restrict:Fun.id ~keep:(fun _->true) ~seed model in
  let expected=S.Explore.explore ~check local in
  let compacted=ref 0 and probes=ref 0 and ticks=ref 0 in
  let baseline=S.Phase.explore_phase_auxiliary ~check ~budget:(fun f->f ~check;true)
    ~compaction_budget:(fun f->f ~check;true)
    ~population_budget:(fun f->f ~check:(fun()->incr ticks);true)
    ~intersects:B.intersects ~on_round:ignore local in
  assert(B.equals expected (baseline.restore ()));
  let result=S.Phase.explore_phase_auxiliary ~check ~budget:(fun f->f ~check;true)
    ~compaction_budget:(fun f->f ~check;true)
    ~on_compaction:(fun()->incr compacted)
    ~population_budget:(fun f->assert(!compacted=size);incr probes;
      if !probes>1 then (f ~check;true) else
      let left=ref (!ticks-10) in let exception Expired in
      try f ~check:(fun()->decr left;if !left<=0 then raise Expired);true with Expired->false)
    ~intersects:B.intersects ~on_round:ignore local in
  assert(!compacted=size);
  assert(List.assoc "phase_auxiliary_symmetry_groups" result.auxiliary_details=`Int 1);
  assert(List.assoc "phase_auxiliary_population_resumes" result.auxiliary_details=`Int 1);
  assert(List.assoc "phase_auxiliary_symmetry_members" result.auxiliary_details=`Int size);
  assert(List.assoc "phase_auxiliary_compact_pending" result.auxiliary_details=`Int 0);
  assert(List.length result.compact_vars=2*size);
  assert(B.equals expected (result.restore ()));
  assert(B.count_exact result.compact_vars result.compact_root=B.count_exact(S.Model.vars local)expected);
  let quotient=S.Phase.explore_phase_auxiliary ~check ~budget:(fun f->f ~check;true)
    ~compaction_budget:(fun f->f ~check;true) ~persistent_population:true
    ~and_exists_many:B.and_exists_many ~intersects:B.intersects ~on_round:ignore local in
  assert(List.assoc "phase_auxiliary_persistent_populations" quotient.auxiliary_details=`Int 1);
  assert(List.length quotient.compact_vars<2*size);
  assert(Z.to_string(quotient.count_states ())=B.count_exact(S.Model.vars local)expected);
  let guard=B.(S.Model.token_value local 0 Z.one &&& S.Model.token_value local 5 Z.one) in
  assert(Z.to_string(quotient.count_where guard)=B.count_exact(S.Model.vars local)B.(expected &&& guard));
  assert(quotient.intersects_where guard=B.intersects expected guard);
  let event=(S.Model.events model).(Option.get(Array.find_index(fun e->S.Model.event_id e="begin0")(S.Model.events model))) in
  let transfer=Option.get(quotient.transfer_quotient
    ~reads:[S.Model.event_guard event;S.Model.event_overflow event]
    ~writes:(B.VarsSet.from_list(S.Model.event_write_set event))
    (S.Image.image model event)) in
  assert(B.equals (transfer.expand_quotient transfer.quotient_root) (S.Image.image model event expected));
  assert(B.equals expected (quotient.restore ()))

let () =
  let module B=Robdds.Table.Make(Symbolic.V) in
  let module M=Monotone_space.Make(B) in
  (* Count a population of reversible local states, then transfer one member
     to an irreversible phase while the other members stay in histogram
     coordinates. Every original marking and labelled firing must count. *)
  let size=6 in
  let places=Array.init(4*size)(fun p->Petri.{id="node"^string_of_int(p/4)^"_"^string_of_int(p mod 4);
    initial=z(if p mod 4=0 then 1 else 0)}) in
  let transitions=List.init size(fun i->
    let a=4*i in
    List.map(fun(name,src,dst)->Petri.Arcs.transition (name^string_of_int i)
      [a+src,Z.one] [a+dst,Z.one])
      ["wait",0,1;"retry",1,2;"back",2,0;"insert",0,3;"observe",3,3])
    |>List.concat|>Array.of_list in
  let net=Petri.{places;transitions;metadata=[]} in
  let config={config with multispace="force";auto_strat=true;strategy="block-delta";order="pnml"} in
  let global=Symbolic.prepare ~check ~marking_certificates:true net config in
  let families=Symmetry.detect_local ~check net in
  let plan=Option.get(Monotone_space.prepare ~check ~families net config global) in
  let quotient_transfers=ref 0 and persistent=ref 0 in
  let progress step fields=
    if step="phase_complete" then begin
      (match List.assoc_opt "phase_auxiliary_quotient_transfers" fields with Some(`Int n)->quotient_transfers:= !quotient_transfers+n | _->());
      (match List.assoc_opt "phase_auxiliary_persistent_populations" fields with Some(`Int n)->persistent:= !persistent+n | _->())
    end in
  let result=M.solve ~check ~progress ~backend:Config.Table
    ~known_max_tokens:None ~known_max_place:None global net config plan in
  let explicit=Explicit.explore ~bound:Z.one net in
  assert(!persistent>0 && !quotient_transfers>0);
  assert(Z.equal result.states(z(Array.length explicit.states)));
  assert(Z.equal result.transitions(z(Array.fold_left(fun n edges->n+List.length edges)0 explicit.edges)))
