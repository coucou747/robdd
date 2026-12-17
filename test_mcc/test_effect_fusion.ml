open Lib_mcc

let () =
  let attempts=ref 0 and reasons=ref [] in
  let result=Property_schedule.solve ~retry_work:true ~check:ignore
    ~deadline:(Unix.gettimeofday()+.5.) ~memory:max_int ~reclaim:ignore
    ~defer:(fun _ _ reason->reasons:=reason::!reasons) ["published",Some true;"work",None]
    (fun ~check _->
      check();incr attempts;
      if !attempts<3 then raise(Property_schedule.Slice Property_schedule.Work);
      false) in
  assert(result=[true;false] && !reasons=[Property_schedule.Work;Property_schedule.Work])

let () =
  let recovered=ref false in
  let result=Property_schedule.solve ~retry_work:true ~check:ignore
    ~deadline:(Unix.gettimeofday()+.5.) ~memory:max_int ~reclaim:ignore
    ~defer:(fun _ _ _->()) ["work",None]
    ~work_fallback:(fun ~check _->check();recovered:=true;true)
    (fun ~check _->check();raise(Property_schedule.Slice Property_schedule.Work)) in
  assert(result=[true] && !recovered)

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
    let cursor=S.start_preimage ~and_exists_bounded:B.and_exists_bounded fused target in
    let checks=ref 0 in
    let exception Slice in
    (try ignore(S.resume_preimage ~check:(fun()->incr checks;if !checks=3 then raise Slice)cursor);
         assert false
     with Slice->());
    assert(B.equals (S.pre fused target) (S.resume_preimage ~check:ignore cursor));
    let bounded ~work vars left right =
      if work=100_000 then None else B.and_exists_bounded ~work vars left right in
    assert(B.equals (S.pre fused target) (S.pre ~and_exists_bounded:bounded fused target));
    let bounded ~work vars left right =
      if work<4_000_000 then None else B.and_exists_bounded ~work vars left right in
    let cursor=S.start_preimage ~and_exists_bounded:bounded fused target in
    let rec finish budget =
      try S.resume_preimage ~check:ignore cursor with Property_schedule.Slice Property_schedule.Work->
        assert(budget>0);finish(budget-1) in
    assert(B.equals (S.pre fused target) (finish 12));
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

let () =
  let places=Array.map(fun (id,n)->{Petri.id;initial=Z.of_int n})
    [|"counter",1;"trigger",0;"gate",0|] in
  let transitions=[|
    Petri.Arcs.transition "clear" [0,Z.one] [1,Z.one];
    Petri.Arcs.transition "arm" [1,Z.one] [2,Z.one];
    Petri.Arcs.transition "grow" [2,Z.one] [2,Z.one;0,Z.one]
  |] in
  let net=Petri.{places;transitions;metadata=[]} in
  let model=S.compile net {Config.defaults with bounds="uniform";bound=Z.one;
    strategy="block-delta";group=1;workers=1} in
  match S.explore ~on_bound_exceeded:(fun witness->raise(Bound.Overflow witness)) model with
  | _->assert false
  | exception Bound.Overflow witness->
    assert(witness.transition="grow");
    assert(S.overflow_static_pruned model>0);
    assert(List.exists(fun (violation:Bound.violation)->
      violation.place=0 && Z.equal violation.required (Z.of_int 2))witness.violations)

let () =
  let places=Array.mapi(fun i id->Petri.{id;initial=if i=0 then Z.one else Z.zero})
    [|"left";"right";"done";"counter";"spare"|] in
  let event id input output=
    let arcs=List.map(fun p->p,Z.one) in
    Petri.Arcs.transition id (arcs input) (arcs output) in
  let net=Petri.{places;transitions=[|
    event "switch" [0] [1];
    event "finish_left" [0] [2;3];
    event "finish_right" [1] [2;3];
    event "park" [2] [4];
    event "grow" [] [3]
  |];metadata=[]} in
  let config=Config.{defaults with bounds="uniform";bound=Z.of_int 4;workers=1} in
  let m=S.compile net config in
  assert(Array.length (S.events m)=5);
  assert(Array.length (S.image_events m)=4);
  let left=S.marking m [|Z.one;Z.zero;Z.zero;Z.of_int 2;Z.zero|] in
  let right=S.marking m [|Z.zero;Z.one;Z.zero;Z.of_int 2;Z.zero|] in
  let sources=B.(left ||| right) in
  let original=Array.to_list (S.events m) |> List.map(fun e->S.image m e sources) |> S.any in
  assert(B.equals (S.post m sources) original);
  let target=S.marking m [|Z.zero;Z.zero;Z.one;Z.of_int 3;Z.zero|] in
  let original=Array.to_list (S.events m) |> List.map(fun e->S.preimage m e target) |> S.any in
  assert(B.equals (S.pre m target) original)

let () =
  let places=Array.mapi(fun i id->Petri.{id;initial=if i=0 then Z.one else Z.zero})
    [|"start";"a";"b";"done"|] in
  let move id source target=Petri.Arcs.transition id [source,Z.one] [target,Z.one] in
  let transitions=[|move "choose_a" 0 1;move "choose_b" 0 2;
    move "finish_a" 1 3;move "reset_b" 2 0;move "choose_a_again" 0 1|] in
  let net=Petri.{places;transitions;metadata=[]} in
  let config=Config.{defaults with relation="groups-same-write";strategy="block-closure";workers=1} in
  Config.validate config;
  let m=S.compile net config in
  assert(Array.length (S.events m)=Array.length transitions);
  assert(Array.length (S.image_events m)=1);
  let graph=Explicit.explore ~bound:Z.one net in
  let reached=S.explore m in
  assert(Z.equal (Z.of_string(B.count_exact (S.vars m) reached))
    (Z.of_int(Array.length graph.states)));
  Array.iteri(fun i marking->
    let point=S.marking m marking in
    let successors=List.map(fun (_,j)->S.marking m graph.states.(j))graph.edges.(i) |> S.any in
    assert(B.equals (S.post m point) successors);
    Array.iter(fun (event:Petri.transition)->
      let expected=Petri.enabled event marking in
      let guard=P.evaluate ~check:ignore m point (Property.Fireable[event.id]) in
      assert(expected=not(B.equals guard B.f)))transitions)graph.states

let () =
  let module B=Robdds.Table.Make(Symbolic.V) in
  let module S=Symbolic.Make(B) in
  let places=Array.mapi(fun i id->Petri.{id;initial=if i=0 then Z.one else Z.zero})
    [|"start";"a";"b";"done";"counter"|] in
  let move id source target=Petri.Arcs.transition id [source,Z.one] [target,Z.one] in
  let transitions=[|move "choose_a" 0 1;move "choose_b" 0 2;
    move "finish_a" 1 3;move "reset_b" 2 0;
    Petri.Arcs.transition "grow" [] [4,Z.one]|] in
  let net=Petri.{places;transitions;metadata=[]} in
  let config=Config.{defaults with relation="groups-same-write";strategy="block-closure";
    bounds="uniform";bound=Z.of_int 1023;workers=1} in
  let plan=Symbolic.prepare net config in
  let m=S.compile_prepared ~backend:Config.Table plan net config in
  let union=Array.find_opt(fun event->S.event_id event="choose_a")(S.image_events m)
    |> Option.get in
  let written=S.event_write_set union in
  assert(List.exists(fun v->v>List.hd written && not(List.mem v written))(S.vars m));
  let point i=S.marking m [|Z.one;Z.zero;Z.zero;Z.zero;Z.of_int i|] in
  let source=B.(point 43 ||| point 711) in
  let expected=Array.to_list (S.events m) |> List.filter(fun e->S.event_id e<>"grow")
    |> List.map(fun e->S.image m e source) |> S.any in
  assert(B.equals (S.image m union source) expected)

let () =
  let places=Array.map(fun id->Petri.{id;initial=Z.zero})[|"sum";"left";"right"|] in
  let transitions=[|
    Petri.Arcs.transition "inc_left" [] [0,Z.one;1,Z.one];
    Petri.Arcs.transition "inc_right" [] [0,Z.one;2,Z.one]
  |] in
  let net=Petri.{places;transitions;metadata=[]} in
  let config=Config.{defaults with strategy="block-delta";group=1;workers=1} in
  let plan=Symbolic.prepare ~marking_certificates:true net config in
  let model=S.compile_prepared ~backend:Config.C68mt plan net config in
  let reduction=Option.get (S.reduction model) in
  assert((Reduction.implied_bounds reduction).(0));
  assert(Z.equal (S.bounds model).(0) (Z.of_int 2));
  assert(List.length(S.vars model)=2);
  let both=S.marking model [|Z.of_int 2;Z.one;Z.one|] in
  let bits=S.token_bits model 0 in
  assert(B.equals (B.(&&&) both bits.(1)) both);
  match S.explore ~on_bound_exceeded:(fun witness->raise(Bound.Overflow witness)) model with
  | _->assert false
  | exception Bound.Overflow witness->
    assert(List.exists(fun (violation:Bound.violation)->violation.place<>0)witness.violations)

let () =
  let places=Array.mapi(fun i id->Petri.{id;initial=if i=0 then Z.one else Z.zero})
    [|"start";"a";"b";"end"|] in
  let move id source target=Petri.Arcs.transition id [source,Z.one] [target,Z.one] in
  let transitions=[|move "finish" 2 3;move "advance" 1 2;move "start" 0 1|] in
  let net=Petri.{places;transitions;metadata=[]} in
  let graph=Explicit.explore ~bound:Z.one net in
  List.iter(fun relation->
    let model=S.compile net {Config.defaults with strategy="block-delta";relation;
      group=1;workers=1} in
    let expected=Array.to_list(Array.map(S.marking model)graph.states) |> S.any in
    assert(B.equals (S.explore model) expected)
  )["local";"partitioned"]

let () =
  let groups=130 in
  let places=Array.init (1+4*groups)(fun i->
    Petri.{id=string_of_int i;initial=if i>0 && (i-1) mod 4=0 then Z.one else Z.zero}) in
  let transitions=Array.init (1+3*groups)(fun i->
    if i=3*groups then Petri.Arcs.transition "positive" [0,Z.one] [0,Z.one]
    else
      let source=1+4*(i/3)+(i mod 3) in
      let post=(source+1,Z.one)::(if i mod 3=2 then [0,Z.one] else []) in
      Petri.Arcs.transition ("move"^string_of_int i) [source,Z.one] post) in
  let net=Petri.{places;transitions;metadata=[]} in
  let config=Config.{defaults with auto_strat=true;workers=1} in
  let plan=Symbolic.prepare ~marking_certificates:true net config in
  let reduction,layout=match plan with
    | Symbolic.Reduced(reduction,layout,_)->reduction,layout
    | Symbolic.Legacy _->assert false in
  assert(Config.backend layout.required=Config.Table);
  assert(List.mem_assoc 0 (Reduction.equations reduction));
  let grouped=Auto_strategy.keep_exclusive_codes_together ~check:ignore net reduction layout
    |> Option.get in
  let positions=Option.get grouped.positions in
  let expected=Array.to_list(Array.mapi(fun group width->
    List.init (Z.to_int width)(fun bit->group,bit))layout.widths) |> List.concat in
  assert(positions=expected);
  let module B=Robdds.Table.Make(Symbolic.V) in
  let module S=Symbolic.Make(B) in
  B.with_budget ~memory:(512*1024*1024) ~check:ignore (fun()->
    let plan=Symbolic.Reduced(reduction,grouped,[]) in
    let model=S.compile_prepared ~backend:Config.Table plan net config in
    let positive=Array.find_opt(fun event->S.event_id event="positive")(S.events model)
      |> Option.get |> S.event_guard in
    assert(B.count_nodes positive<8*groups);
    assert(B.equals B.f (B.(&&&) positive (S.initial model)));
    let inserted=Array.fold_left(fun marking tr->Petri.fire tr marking)
      (Petri.initial net) (Array.sub transitions 0 3) in
    let point=S.marking model inserted in
    assert(B.equals point (B.(&&&) point positive)))
