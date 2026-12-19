open Lib_mcc
module B=Robdds.C68MT.Make(struct let workers=1 let segments=64 end)(Symbolic.V)
module S=Symbolic.Make(B)
module P=Property.Make(B)

let place id initial : Petri.place = {id;initial=Z.of_int initial}
let transition id pre post : Petri.transition =
  Petri.transition_of_arrays id (Array.map Z.of_int pre) (Array.map Z.of_int post)
let net places transitions : Petri.t = {places;transitions;metadata=[]}

let () =
  let places=[|place "start" 1;place "ready" 0;place "done" 0|] in
  let disabled=Array.init 300 (fun i->
    transition ("blocked"^string_of_int i) [|2;0;0|] [|0;0;2|]) in
  let first=[|transition "prepare" [|1;0;0|] [|0;1;0|];
    transition "finish" [|0;1;0|] [|0;0;1|]|] in
  let model=net places (Array.append first disabled) in
  let trace=Explicit.find_deadlock ~check:ignore ~samples:1 ~steps:2 model in
  let path,markings=Option.get trace in
  assert(path=["prepare";"finish"]);
  assert(List.map (fun marking->Array.to_list(Array.map Z.to_int marking))markings=
    [[1;0;0];[0;1;0];[0;0;1]]);
  assert(Explicit.find_deadlock ~check:ignore ~samples:2 ~steps:1 model=None)

let () =
  let places=[|place "stock" 10;place "left" 0;place "right" 0;place "finish" 0|] in
  let events=[|transition "join" [|0;2;3;0|] [|0;0;0;4|];
    transition "fork" [|2;0;0;0|] [|0;2;3;0|]|] in
  let model=net places events in
  let expected=Array.map Z.of_int [|10;10;15;20|] in
  assert(Petri.acyclic_bounds ~check:ignore model=Some expected);
  let reduction=Reduction.analyze model Config.defaults in
  assert(Array.for_all Fun.id (Reduction.certified reduction));
  assert(Array.for_all2 Z.leq (Reduction.bounds reduction) expected);
  let source=transition "source" [|0;0;0;0|] [|1;0;0;0|] in
  assert(Petri.acyclic_bounds ~check:ignore (net places (Array.append events [|source|]))=None);
  let cycle=transition "cycle" [|0;0;0;1|] [|1;0;0;0|] in
  assert(Petri.acyclic_bounds ~check:ignore (net places (Array.append events [|cycle|]))=None)

let () =
  let net=net [|place "slots" 3;place "a" 0;place "b" 0|]
    [|transition "put_a" [|1;0;0|] [|0;1;0|];
      transition "put_b" [|1;0;0|] [|0;0;1|];
      transition "drop_a" [|0;1;0|] [|0;0;0|]|] in
  let reduction=Reduction.analyze ~check:ignore net Config.defaults in
  let simplify=Property.simplify_reachable ~check:ignore net reduction in
  let open Property in
  let target=Le(Constant(Z.of_int 5),Tokens["a";"b"]) in
  assert(simplify (AX(AU(True,EU(True,target))))=AX False);
  assert(simplify (Le(Constant(Z.of_int 3),Tokens["a";"b"]))<>False)

let () =
  let net=net [|place "raw" 100;place "p" 0;place "cap" 100;place "q" 0|]
    [|transition "make_p" [|1;0;0;0|] [|0;1;0;0|];
      transition "make_q" [|0;1;1;0|] [|0;1;0;1|]|] in
  let reduction=Reduction.analyze ~check:ignore net Config.defaults in
  let published=ref [] in
  let results=Explicit.upper_bound_witnesses ~check:ignore
    ~on_result:(fun id n->published:=(id,Z.to_int n)::!published) net reduction
    ["initial",["raw"];"joint",["p";"q"];"unattained",["raw";"q"]] in
  assert (List.sort compare !published=["initial",100;"joint",200]);
  assert (List.assoc "initial" results=(Z.of_int 100,[]));
  assert (List.assoc "joint" results=(Z.of_int 200,["make_p",Z.of_int 100;"make_q",Z.of_int 100]))

let () =
  let directory=Filename.temp_file "mcc-answers" "" in
  Sys.remove directory;
  Unix.mkdir directory 0o700;
  let checkpoint=Filename.concat directory "partial-result.json" in
  let previous=Sys.getenv_opt "MCC_RUN_DIR" in
  Fun.protect ~finally:(fun()->
    Unix.putenv "MCC_RUN_DIR" (Option.value ~default:"" previous);
    if Sys.file_exists checkpoint then Sys.remove checkpoint;
    Unix.rmdir directory
  ) (fun()->
    Unix.putenv "MCC_RUN_DIR" directory;
    Progress.without_answers(fun()->
      Progress.start_answers ["model_sha256",`String "test-model"];
      let config={Config.defaults with exam="UpperBounds";workers=1} in
      let model=S.Compile.compile (net [|place "p" 3|] [||]) config in
      let reached=S.Explore.explore model in
      let on_result id n =
        Progress.verdict (id,`String(Z.to_string n));
        Status.fail Timeout "synthetic timeout after the first result" in
      (match P.upper_bounds ~check:ignore ~on_result model reached ["first",["p"];"later",["p"]] with
       | _->assert false
       | exception Status.Error(Status.Timeout,_)->());
      let open Yojson.Safe.Util in
      let snapshot=Yojson.Safe.from_file checkpoint in
      assert (member "model_sha256" snapshot=`String "test-model");
      assert (snapshot |> member "result" |> member "verdicts" = `Assoc["first",`String "3"])))

let () =
  let module E=Petri_reduction.Equations in
  let q=Q.of_int in
  let original=E.{constant=q 10;terms=[1,q (-2);2,q 1]} in
  let dependent=E.{constant=q 1;terms=[1,q 3]} in
  let residual=E.{constant=q (-5);terms=[1,q 1;4,q 1]} in
  let equations,residuals=E.exchange ~keep:0 ~remove:1
    [0,original;3,dependent] [residual] in
  List.iter(fun values->
    let values=Array.map Z.of_int values in
    List.iter(fun (i,e)->assert(Z.equal (E.evaluate_integer e values) values.(i)))equations;
    List.iter(fun e->assert(Z.equal (E.evaluate_integer e values) Z.zero))residuals
  )[[|7;2;1;7;3|];[|5;4;3;13;1|]]

let () =
  let guarded=net [|place "p" 255;place "q" 0;place "r" 0|]
    [|transition "large" [|128;0;0|] [|0;128;0|];
      transition "return" [|0;255;0|] [|1;254;0|];
      transition "forward" [|0;255;0|] [|0;254;1|];
      transition "back" [|0;0;255|] [|0;1;254|];
      transition "back-two" [|0;0;254|] [|0;2;252|]|] in
  let config={Config.defaults with workers=1;representation="relation"} in
  let original=Reduction.analyze guarded config in
  let result=Layout.reduce guarded config in
  assert(List.mem_assoc 0 (Reduction.equations original));
  assert(not(List.mem_assoc 0 (Reduction.equations result)));
  assert(Z.equal (Layout.make guarded config original).required
    (Layout.make guarded config result).required);
  let model=S.Compile.compile guarded config in
  let reached=S.Explore.explore model in
  assert(B.count_exact (S.Model.vars model) reached="2");
  assert(not(B.equals B.f (B.(&&&) reached (S.Model.marking model [|Z.of_int 127;Z.of_int 128;Z.zero|]))))

let () =
  let find pre post =
    let places=Array.mapi(fun i _->string_of_int i,Z.zero)pre in
    Petri_reduction.Net.of_arrays places [|"step",Array.map Z.of_int pre,Array.map Z.of_int post|]
    |> Petri_reduction.Incidence.make |> Petri_reduction.Invariants.find in
  let result=find [|7;11;0;0|] [|0;0;13;17|] in
  let expected=Array.map (Array.map Z.of_int)
    [|[|13;0;7;0|];[|17;0;0;7|];[|0;13;11;0|];[|0;17;0;11|]|] in
  assert(result.nonnegative_complete);
  assert(Array.length result.basis=3);
  assert(Array.length result.nonnegative=Array.length expected);
  Array.iter(fun ray->assert(Array.exists((=)ray)result.nonnegative))expected;
  let empty=find [|0;0|] [|1;1|] in
  assert(empty.nonnegative_complete && Array.length empty.basis=1 && empty.nonnegative=[||])

let () =
  let module Net=Petri_reduction.Net in
  let module Invariants=Petri_reduction.Invariants in
  let places=[|"p",Z.zero;"q",Z.zero;"r",Z.zero|] in
  let verify rows expected =
    let rows=Array.of_list rows in
    let transitions=Array.mapi (fun i row->
      string_of_int i,Array.make 3 Z.zero,Array.map Z.of_int row) rows in
    let incidence=Net.of_arrays places transitions |> Petri_reduction.Incidence.make in
    let basis=Invariants.basis incidence in
    assert (basis=[|Array.map Z.of_int expected|]) in
  (* A pivot in column q arrives before a row with a nonzero p.
     Elimination must scale p, and exact gcd normalization must divide p. *)
  verify [[|0;2;1|];[|1;1;1|]] [|1;1;-2|];
  verify [[|0;1;1|];[|2;2;4|]] [|1;1;-1|];
  verify [[|2;2;4|];[|0;1;1|]] [|1;1;-1|]

let () =
  Config.check_symbolic_variables Config.symbolic_variable_limit;
  match Config.check_symbolic_variables (Z.succ Config.symbolic_variable_limit) with
  | () -> assert false
  | exception Status.Error(Status.Variable_limit, message) ->
    assert(Status.to_string Status.Variable_limit="UNSUPPORTED");
    assert(message="symbolic layout requires 10001 variables (limit 10000)")

let () =
  (* The only connected pair contributes one ray, and each isolated
     place contributes its own unit ray. *)
  let n=2001 in
  let wide : Petri_reduction.Net.t = {
    places=Array.init n (fun i->Petri_reduction.Net.{id=string_of_int i;initial=Z.zero});
    transitions=[|Petri_reduction.Net.transition "move" [0,Z.one] [1,Z.one]|];
  } in
  let result=Petri_reduction.Invariants.find (Petri_reduction.Incidence.make wide) in
  assert(result.nonnegative_complete);
  assert(Array.length result.basis=n-1);
  let paired=ref false and isolated=Array.make n false in
  Array.iter(fun vector->
    match Petri_reduction.Net.dense_arcs vector with
    | [0,a;1,b] when Z.equal a Z.one && Z.equal b Z.one ->
      assert(not !paired);
      paired:=true
    | [i,value] when i>=2 && i<n && Z.equal value Z.one ->
      assert(not isolated.(i));
      isolated.(i)<-true
    | _->assert false)result.nonnegative;
  assert(!paired);
  for i=2 to n-1 do assert(isolated.(i)) done

let () =
  (* One block exceeds the enumeration limit. Its verified basis candidate
     and the exact ray from the separate constant place both survive. *)
  let n=300 in
  let places=Array.init (n+1)(fun i->string_of_int i,Z.zero) in
  let transitions=Array.init (3*n)(fun t->
    let i=t mod n in
    let pre=Array.make (n+1) Z.zero and post=Array.make (n+1) Z.zero in
    pre.(i)<-Z.one;
    post.((i+1) mod n)<-Z.one;
    string_of_int t,pre,post) in
  let incidence=Petri_reduction.Net.of_arrays places transitions |> Petri_reduction.Incidence.make in
  let result=Petri_reduction.Invariants.find incidence in
  assert(not result.nonnegative_complete);
  let ring=Array.init (n+1)(fun i->if i=n then Z.zero else Z.one) in
  let isolated=Array.init (n+1)(fun i->if i=n then Z.one else Z.zero) in
  assert(Array.exists((=)ring)result.nonnegative);
  assert(Array.exists((=)isolated)result.nonnegative);
  Array.iter(fun vector->assert(Petri_reduction.Invariants.verify incidence vector))result.nonnegative

let () =
  let duplicates=net [|place "left" 1;place "right" 1|]
    [|transition "forward" [|1;1|] [|0;0|];
      transition "forward-copy" [|1;1|] [|0;0|]|] in
  let analysis=Petri_reduction.Engine.reduce (Petri_reduction.Net.of_arrays
    [|"left",Z.one;"right",Z.one|]
    [|"forward",[|Z.one;Z.one|],[|Z.zero;Z.zero|];
      "forward-copy",[|Z.one;Z.one|],[|Z.zero;Z.zero|]|]) in
  assert(analysis.Petri_reduction.Engine.duplicates.places<>[]);
  assert(analysis.duplicates.transitions<>[]);
  assert(Array.length analysis.reduced_net.places=1);
  assert(Array.length analysis.reduced_net.transitions=1);
  let context=Petri_reduction.Properties.{exam="ReachabilityFireability";
    properties=[Le(Tokens["left";"right"],Constant(Z.of_int 2));Fireable["forward-copy"]]} in
  let rewritten=Petri_reduction.Properties.rewrite_context analysis.property_mapping context in
  Petri_reduction.Properties.validate_context analysis.reduced_net rewritten;
  assert(rewritten.properties=[
    Petri_reduction.Properties.Le(
      Petri_reduction.Properties.Sum[
        Petri_reduction.Properties.Tokens["left"];
        Petri_reduction.Properties.Tokens["left"]],
      Petri_reduction.Properties.Constant(Z.of_int 2));
    Petri_reduction.Properties.Fireable["forward"]]);
  let model=S.Compile.compile duplicates {Config.defaults with workers=1} in
  assert((S.Model.required_variables model)=1);
  assert(Array.length (S.Model.events model)=2);
  assert(Array.length (S.Model.explore_events model)=1);
  let reached=S.Explore.explore model in
  assert(B.count_exact (S.Model.vars model) reached="2");
  List.iter(fun id->
    let formula=Property.Fireable[id] in
    let actual=P.evaluate ~check:(fun()->()) model reached formula in
    let expected=S.Model.marking model [|Z.one;Z.one|] in
    assert(B.equals actual expected)
  )["forward";"forward-copy"];
  assert(B.count_exact (S.Model.vars model) (S.Image.deadlocks model reached)="1");
  assert(B.equals (S.Model.marking model [|Z.one;Z.one|])
    (P.evaluate ~check:(fun()->()) model reached (Property.EX Property.Deadlock)));

  let guarded=net [|place "control" 1;place "work" 1|]
    [|transition "guarded" [|1;1|] [|1;0|];
      transition "unguarded" [|0;1|] [|0;0|]|] in
  let guarded_model=S.Compile.compile guarded {Config.defaults with workers=1} in
  assert(Array.length (S.Model.events guarded_model)=2);
  assert(Array.length (S.Model.explore_events guarded_model)=1);
  assert(B.count_exact (S.Model.vars guarded_model) (S.Explore.explore guarded_model)="2");
  assert(B.equals (S.Model.marking guarded_model [|Z.one;Z.one|])
    (P.evaluate ~check:(fun()->()) guarded_model (S.Explore.explore guarded_model)
      (Property.Fireable["guarded";"unguarded"])));

  let disabled=net [|place "fixed" 1;place "vacant" 0|]
    [|transition "impossible" [|2;0|] [|2;0|]|] in
  let disabled_model=S.Compile.compile disabled {Config.defaults with workers=1} in
  assert(Array.length (S.Model.explore_events disabled_model)=0);
  let disabled_reached=S.Explore.explore disabled_model in
  assert(B.count_exact (S.Model.vars disabled_model) disabled_reached="1");
  assert(B.equals disabled_reached (S.Image.deadlocks disabled_model disabled_reached));
  assert(B.equals B.f (P.evaluate ~check:(fun()->()) disabled_model disabled_reached
    (Property.Fireable["impossible"])));

  let weighted=Petri_reduction.Net.of_arrays
    [|"p",Z.zero;"q",Z.one|]
    [|"weighted",[|Z.zero;Z.of_int 2|],[|Z.one;Z.zero|]|] in
  let incidence=Petri_reduction.Incidence.make weighted in
  let invariants=Petri_reduction.Invariants.find incidence in
  let invariant=Array.find_opt(fun v->Array.length v=2 && Z.equal v.(0)(Z.of_int 2) && Z.equal v.(1)Z.one)invariants.basis |> Option.get in
  assert(Petri_reduction.Invariants.verify incidence invariant);
  let reduced=Petri_reduction.Engine.reduce weighted in
  let group=List.find(fun (g:Petri_reduction.Agglomeration.group)->g.coefficients=[|Z.of_int 2;Z.one|])reduced.groups in
  let q_equation=Petri_reduction.Equations.reconstruct group 1 in
  assert(Z.equal (Petri_reduction.Equations.evaluate_integer q_equation [|Z.zero;Z.one|]) Z.one);
  let weighted_pet=net [|place "p" 0;place "q" 2|]
    [|transition "split" [|0;2|] [|1;0|];transition "join" [|1;0|] [|0;2|]|] in
  let weighted_model=S.Compile.compile weighted_pet {Config.defaults with workers=1} in
  let weighted_reached=S.Explore.explore weighted_model in
  assert(B.count_exact (S.Model.vars weighted_model) weighted_reached="2");
  assert((S.Model.required_variables weighted_model)<=1);
  List.iter(fun marking->
    assert(not(B.equals B.f(B.(&&&) weighted_reached(S.Model.marking weighted_model marking))))
  )[[|Z.zero;Z.of_int 2|];[|Z.one;Z.zero|]];
  let q_le_two=P.evaluate ~check:(fun()->()) weighted_model weighted_reached
    (Property.Le(Property.Tokens["q"],Property.Constant(Z.of_int 2))) in
  assert(B.equals q_le_two weighted_reached);
  let cascade=Petri_reduction.Net.of_arrays
    [|"fixed",Z.one;"becomes-fixed",Z.zero|]
    [|"disabled",[|Z.of_int 2;Z.zero|],[|Z.of_int 2;Z.zero|]|] in
  let cascade=Petri_reduction.Engine.reduce cascade in
  assert(Array.length cascade.reduced_net.places=0);
  assert(Array.length cascade.reduced_net.transitions=0);
  assert(List.assoc "fixed" cascade.property_mapping.constant_places=Z.one);
  assert(List.assoc "becomes-fixed" cascade.property_mapping.constant_places=Z.zero);
  assert(List.mem "disabled" cascade.property_mapping.disabled_transitions);
  assert(Petri_reduction.Properties.rewrite_formula cascade.property_mapping
    (Petri_reduction.Properties.Fireable["disabled"]) = Petri_reduction.Properties.Fireable[]);
  print_endline "Petri reductions: exact incidence, duplicate fusion, transition aliases and weighted P-invariant reconstruction passed"
