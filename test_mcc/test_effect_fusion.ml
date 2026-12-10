open Lib_mcc

module B=Robdds.C68MT.Make(struct let workers=1 let segments=64 end)(Symbolic.V)
module S=Symbolic.Make(B)
module P=Property.Make(B)

let () =
  let places=Array.map(fun (id,n)->{Petri.id;initial=Z.of_int n})
      [|"source",1;"target",0;"left-guard",1;"right-guard",0|] in
  let tr id pre post=Petri.Arcs.transition id
      (List.map(fun i->i,Z.one)pre)(List.map(fun i->i,Z.one)post) in
  let net=Petri.{places;transitions=[|
    tr "move-left" [0;2] [1;2];
    tr "move-right" [0;3] [1;3];
    tr "switch" [2] [3];
    tr "switch-back" [3] [2]
  |];metadata=[]} in
  let make effect_fusion=S.compile net {Config.defaults with
      bounds="uniform";bound=Z.one;representation="relation";relation="local";
      effect_fusion;workers=1} in
  let plain=make false and fused=make true in
  let report=S.assignment_fusion_json fused |> Yojson.Safe.Util.member "preimage_effect_fusion" in
  let open Yojson.Safe.Util in
  assert(report |> member "families" |> to_int > 0);
  assert((report |> member "events_after" |> to_int) < (report |> member "events_before" |> to_int));
  let graph=Explicit.explore ~bound:Z.one net in
  Array.iter(fun marking->
    let target=S.marking fused marking in
    assert(B.equals (S.pre fused target) (S.pre plain (S.marking plain marking)));
    Array.iter(fun (tr:Petri.transition)->
      let expected=Array.to_list(Array.mapi(fun i state->
        if Petri.enabled tr state then S.marking fused graph.states.(i) else B.f)graph.states)
        |> S.any in
      let actual=P.evaluate ~check:ignore fused (S.explore fused) (Property.Fireable[tr.id]) in
      assert(B.equals expected actual)
    )net.transitions
  )graph.states;
  print_endline "Same-delta preimage fusion preserves CTL predecessors and named fireability"

let () =
  let places=Array.map(fun (id,n)->{Petri.id;initial=Z.of_int n})
    [|"source",1;"trigger",0;"counter",0|] in
  let transitions=[|
    Petri.Arcs.transition "arm" [0,Z.one] [1,Z.one];
    Petri.Arcs.transition "grow" [1,Z.one] [1,Z.one;2,Z.of_int 2]
  |] in
  let model=S.compile Petri.{places;transitions;metadata=[]}
    {Config.defaults with bounds="uniform";bound=Z.one;strategy="block-closure";workers=1} in
  match S.explore ~on_bound_exceeded:(fun witness->raise(Bound.Overflow witness)) model with
  | _->assert false
  | exception Bound.Overflow witness->
    assert(witness.transition="grow");
    assert(List.exists(fun (violation:Bound.violation)->
      violation.place=2 && Z.equal violation.required (Z.of_int 2))witness.violations)
