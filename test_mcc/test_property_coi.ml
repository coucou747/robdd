open Lib_mcc

module B = Robdds.Table.Make(Symbolic.V)
module S = Symbolic.Make(B)
module P = Property.Make(B)

let z = Z.of_int
let check () = ()

let () =
  let net=Petri.{places=[|{id="counter";initial=Z.zero}|];
    transitions=[|Arcs.transition "increment" [] [0,z 2]|];metadata=[]} in
  let config={Config.defaults with workers=1;reduction="none";relation="local";
    encoding="binary";bounds="uniform";bound=z 96} in
  let model=S.Compile.compile net config in
  let cache=P.create_coi_cache model in
  let exception Suspended in
  let solve target expected =
    let formula=Property.EF(Property.And[
      Property.Le(Property.Constant(z target),Property.Tokens["counter"]);
      Property.Le(Property.Tokens["counter"],Property.Constant(z target))]) in
    let rec attempt count =
      assert(count<200);
      let ticks=ref 0 in
      let check ()=incr ticks;if !ticks=64 then raise Suspended in
      match P.holds_initial_coi ~cache ~check model formula with
      | Some(answer,_)->assert(answer=expected);count
      | None->assert false
      | exception Suspended->attempt(count+1) in
    assert(attempt 0>0) in
  solve 96 true;
  solve 95 false;
  let another=S.Compile.compile net config in
  (match P.holds_initial_coi ~cache ~check another (Property.EF Property.True) with
   | _->assert false | exception Invalid_argument _->());
  P.clear_coi_cache cache;
  print_endline "COI fixed points and preimages resume across slices, including closed-cone refutations"

let () =
  let places = [|
    {Petri.id="source"; initial=z 1};
    {Petri.id="goal"; initial=z 0};
    {Petri.id="noise"; initial=z 1};
    {Petri.id="noise2"; initial=z 1};
  |] in
  let transition id pre post = Petri.Arcs.transition id
      (List.map(fun (i,n)->i,z n)pre) (List.map(fun (i,n)->i,z n)post) in
  let net={Petri.places;transitions=[|
    transition "finish" [0,1] [1,1];
    transition "noise-loop" [2,1] [2,1];
    transition "noise2-loop" [3,1] [3,1];
  |];metadata=[]} in
  let config={Config.defaults with workers=1;relation="local";encoding="binary";
      bounds="uniform";bound=z 2} in
  let model=S.Compile.compile net config in
  let at_least place count = Property.Le(Property.Constant(z count),Property.Tokens[place]) in
  let formulas=[
    Property.EF(at_least "goal" 1),true;
    Property.EF(at_least "noise" 2),false;
    Property.EU(at_least "source" 1,at_least "goal" 1),true;
    Property.EU(at_least "goal" 1,at_least "noise2" 2),false;
  ] in
  List.iter(fun(formula,expected)->
    assert(P.holds_initial_from_domain ~check model formula=expected)
  )formulas;
  let shared=Property.EF(at_least "goal" 1) in
  let cache=P.create_domain_cache model in
  let evaluated formula =
    let runs=ref [] in
    let answer=P.holds_initial_from_domain ~cache ~check model formula
      ~on_fixedpoint:(fun operator _ _->runs:=operator::!runs) in
    answer,List.rev !runs in
  (* Deciding EF at the initial marking alone cannot fill the full-domain cache. *)
  let answer,runs=evaluated shared in
  assert(answer && List.mem "EF" runs);
  let first=Property.AG shared in
  let second=Property.EX shared in
  let _,runs=evaluated first in
  assert(List.mem "EF" runs);
  let hits=P.domain_cache_hits cache in
  let full=P.evaluate ~check model (S.Model.domain model) second in
  let expected=not(B.equals B.f B.(S.Model.initial model &&& full)) in
  let answer,runs=evaluated second in
  assert(answer=expected && not(List.mem "EF" runs) && P.domain_cache_hits cache>hits);
  (* Next-time is intentionally outside the COI fragment: it must retain the
     full transition relation, including transitions which stutter on atoms. *)
  assert(P.holds_initial_from_domain ~check model
      (Property.EX(at_least "noise" 1))=true);
  let all_operators=[
    Property.True; Property.False; Property.Deadlock;
    Property.Fireable ["finish"];
    Property.Neg(at_least "goal" 1);
    Property.And[at_least "source" 1;Property.Neg(at_least "goal" 2)];
    Property.Or[at_least "goal" 1;at_least "noise" 2];
    Property.EX(at_least "goal" 1); Property.AX(at_least "noise" 1);
    Property.EF(at_least "goal" 1); Property.AF(at_least "goal" 1);
    Property.EG(at_least "noise" 1); Property.AG(at_least "noise" 1);
    Property.EU(at_least "source" 1,at_least "goal" 1);
    Property.AU(at_least "source" 1,at_least "goal" 1);
    Property.Neg(Property.EF(at_least "goal" 1));
    Property.And[Property.AG(at_least "noise" 1);Property.EU(at_least "source" 1,at_least "goal" 1)];
  ] in
  let compare_with_full_evaluator net formulas =
    let m=S.Compile.compile net config in
    let domain=S.Model.domain m and initial=S.Model.initial m in
    List.iter(fun formula->
      let full=P.evaluate ~check m domain formula in
      let expected=not(B.equals B.f B.(initial &&& full)) in
      assert(P.holds_initial_from_domain ~check m formula=expected)
    )formulas in
  compare_with_full_evaluator net all_operators;
  let blocked={net with Petri.transitions=[||]} in
  compare_with_full_evaluator blocked [
    Property.True; Property.False; Property.Deadlock; Property.Neg(at_least "source" 1);
    Property.EX(at_least "source" 1); Property.AX(at_least "source" 1);
    Property.EF(at_least "goal" 1); Property.AF(at_least "goal" 1);
    Property.EG(at_least "source" 1); Property.AG(at_least "source" 1);
    Property.EU(at_least "source" 1,at_least "goal" 1);
    Property.AU(at_least "source" 1,at_least "goal" 1);
  ];
  print_endline "Demand-directed CTL preserves full-evaluator verdicts, including deadlocks"

let () =
  let length=21 in
  let places=Array.init length (fun i->
    Petri.{id="p"^string_of_int i;initial=if i=0 then Z.one else Z.zero}) in
  let transitions=Array.init (length-1) (fun i->
    Petri.Arcs.transition ("step"^string_of_int i) [i,Z.one] [i+1,Z.one]) in
  let net=Petri.{places;transitions;metadata=[]} in
  let config={Config.defaults with workers=1;relation="local";bounds="uniform";bound=Z.one} in
  let model=S.Compile.compile net config in
  let target=Property.Le(Property.Constant Z.one,Property.Tokens[places.(length-1).id]) in
  let query=Property.Neg(Property.EF target) in
  let cache=P.create_domain_cache model in
  let exception Suspended in
  (match P.holds_initial_from_domain ~check ~cache model query
      ~on_fixedpoint:(fun _ iteration resolution->
        if iteration=16 && resolution="running" then raise Suspended) with
   | _->assert false
   | exception Suspended->());
  let resumed=ref None in
  let answer=P.holds_initial_from_domain ~check ~cache model query
    ~on_fixedpoint:(fun _ iteration resolution->
      if resolution="resumed" then resumed:=Some iteration) in
  assert(!resumed=Some 16);
  assert(not answer && answer=P.holds_initial_from_domain ~check model query)

let () =
  let module L=Ltl.Make(B) in
  let region=[|B.t;B.t;B.t|] and seed=[|B.f;B.f;B.t|] in
  let initial=L.{seen=seed;frontier=seed} in
  let empty=Array.for_all(B.equals B.f) in
  let predecessor target q=if q<2 then target.(q+1) else B.f in
  let run ~check ~save state =
    L.backward_layers ~check ~empty ~extend:ignore ~stop:(fun _->false)
      ~predecessor ~save region state in
  let saved=ref initial and iterations=ref 0 in
  let exception Suspended in
  let check ()=incr iterations;if !iterations=2 then raise Suspended in
  (match run ~check ~save:(fun state->saved:=state) initial with
   | _->assert false
   | exception Suspended->());
  assert(Array.for_all2 B.equals (!saved).seen [|B.f;B.t;B.t|]);
  iterations:=0;
  let resumed=run ~check:(fun()->incr iterations) ~save:ignore !saved in
  let fresh=run ~check:ignore ~save:ignore initial in
  assert(Array.for_all2 B.equals fresh resumed && !iterations=2)

let () =
  let bit_vector width index=Array.init width (fun i->B.asserttrue(index i)) in
  let width=8 in
  let paired=S.Arithmetic.compare_unsigned ~check
    (bit_vector width (fun i->2*i)) (bit_vector width (fun i->2*i+1)) in
  let blocked=S.Arithmetic.compare_unsigned ~check
    (bit_vector width Fun.id) (bit_vector width (fun i->width+i)) in
  assert(B.count_nodes paired < B.count_nodes blocked);
  let left=bit_vector 3 (fun i->2*i) and right=bit_vector 5 (fun i->2*i+1) in
  let predicate=S.Arithmetic.compare_unsigned ~check left right in
  for x=0 to 7 do
    for y=0 to 31 do
      let value i=let n=if i mod 2=0 then x else y in n land (1 lsl (i/2))<>0 in
      assert(B.fetch value predicate=(x<=y))
    done
  done;
  assert(B.equals B.t (S.Arithmetic.compare_unsigned ~check [||] right));
  assert(B.equals B.f (S.Arithmetic.compare_unsigned ~check [|B.t|] [||]));
  let places=Array.map(fun id->({Petri.id;initial=Z.zero}:Petri.place))[|"left";"right"|] in
  let net=Petri.{places;transitions=[||];metadata=[]} in
  let config={Config.defaults with reduction="none";encoding="binary";bounds="uniform";bound=z 3} in
  let model=S.Compile.compile ~check net config in
  let reached=S.Model.domain model in
  let formula=Property.Le(Property.Tokens["left"],Property.Tokens["right"]) in
  let predicate=P.evaluate ~check model reached formula in
  for x=0 to 3 do
    for y=0 to 3 do
      let marking=S.Model.marking model [|z x;z y|] in
      assert(B.(not(equals (marking &&& predicate) f))=(x<=y))
    done
  done
