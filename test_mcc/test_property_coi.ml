open Lib_mcc

module B = Robdds.Table.Make(Symbolic.V)
module S = Symbolic.Make(B)
module P = Property.Make(B)

let z = Z.of_int
let check () = ()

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
  let model=S.compile net config in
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
    let m=S.compile net config in
    let domain=S.domain m and initial=S.initial m in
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
