open Lib_mcc

let () =
  let length=8 in
  let chain=Array.init (length+1)(fun p->Petri.{id="chain_"^string_of_int p;initial=Z.of_int(Bool.to_int(p=0))}) in
  let branch=Array.map(fun (id,n)->Petri.{id;initial=Z.of_int n})
    [|"choice",1;"left",0;"right",0;"capacity",1;"unattained",0|] in
  (* The old bounded forward search skipped models with this many places. *)
  let padding=Array.init 256(fun i->Petri.{id="idle_"^string_of_int i;initial=Z.zero}) in
  let places=Array.concat [chain;branch;padding] in
  let choice=length+1 and left=length+2 and right=length+3
  and capacity=length+4 and unattained=length+5 in
  let transition id pre post =
    let unit places=List.map(fun p->p,Z.one)places in
    Petri.Arcs.transition id (unit pre) (unit post) in
  let chain_firings=Array.init length(fun p->
    transition ("advance_"^string_of_int p) [p] [p+1]) in
  let transitions=Array.append chain_firings
    [|transition "choose_left" [choice] [left];
      transition "choose_right" [choice] [right];
      (* The capacity places certify at most one token in unattained.
         The two read guards can never be satisfied together. *)
      transition "unreachable" [left;right;capacity] [left;right;unattained]|] in
  let net=Petri.{places;transitions;metadata=[]} in
  let reduction=Reduction.analyze net Config.defaults in
  let bounds=Reduction.bounds reduction and certified=Reduction.certified reduction in
  assert (certified.(length) && Z.equal bounds.(length) Z.one);
  assert (certified.(unattained) && Z.equal bounds.(unattained) Z.one);
  let queries=["unattained",["unattained"];"long",["chain_8"];"initial",["chain_0"]] in
  let published=ref [] in
  let results=Explicit.upper_bound_witnesses ~check:ignore
    ~on_result:(fun id n->published:=(id,n)::!published) net reduction queries in
  assert (List.sort compare !published=["initial",Z.one;"long",Z.one;"unattained",Z.zero]);
  assert (List.assoc "unattained" results=(Z.zero,[]));
  let maximum,path=List.assoc "long" results in
  let marking=List.fold_left(fun marking (id,count)->
    assert (Z.equal count Z.one);
    Petri.fire (Petri.transition net id) marking)(Petri.initial net)path in
  assert (List.length path=length && Z.equal marking.(length) maximum);
  let full=Explicit.explore ~bound:Z.one net in
  let exact place=Array.fold_left(fun value marking->Z.max value marking.(place))Z.zero full.states in
  assert (Z.equal maximum (exact length));
  assert (Z.equal (exact unattained) Z.zero);
  assert (Explicit.upper_bound_witnesses ~timeout:0. ~check:ignore
    ~on_result:(fun _ _->()) net reduction queries=["initial",(Z.one,[])]);
  let sums=Explicit.upper_bound_witnesses ~check:ignore ~on_result:(fun _ _->()) net reduction
    ["joint",["chain_8";"left"];"conflicting",["left";"unattained"];
     "group",["left";"left";"right";"right"]] in
  assert (not(List.mem_assoc "conflicting" sums));
  List.iter(fun (id,indices)->
    let maximum,path=List.assoc id sums in
    let marking=List.fold_left(fun marking (event,count)->
      assert(Z.equal count Z.one);
      Petri.fire (Petri.transition net event) marking)(Petri.initial net)path in
    assert(Z.equal maximum (Z.of_int 2));
    assert(Z.equal maximum (List.fold_left(fun value place->Z.add value marking.(place))Z.zero indices))
  )["joint",[length;left];"group",[left;left;right;right]];
  print_endline "Focused UpperBounds witnesses match exhaustive maxima"

let () =
  (* The emitted tokens make the sum of all places increase, while the
     token in the ring gives a one-token bound at every ring position. *)
  let size=2048 and target=71 in
  let name i="ring_"^string_of_int i in
  let places=Array.init (size+1)(fun i->
    if i=size then Petri.{id="emitted";initial=Z.zero}
    else Petri.{id=name i;initial=Z.of_int(Bool.to_int(i=0))}) in
  let transitions=Array.init size(fun i->
    Petri.Arcs.transition ("step_"^string_of_int i) [i,Z.one]
      [(i+1) mod size,Z.one;size,Z.one]) in
  let transitions=Array.append transitions
    [|Petri.Arcs.transition "discard" [size-1,Z.one] []|] in
  let net=Petri.{places;transitions;metadata=[]} in
  let reduction=Reduction.analyze net Config.defaults in
  assert (not (Reduction.certified reduction).(target));
  let targets=[target;target+1;target+2;size] in
  let certificates workers=Reduction.targeted_place_bounds ~workers ~check:ignore
    ~deadline:(Unix.gettimeofday()+.5.) net targets in
  assert(certificates 4=certificates 1);
  let published=ref [] and certificates=ref [] in
  let results=Explicit.upper_bound_witnesses ~check:ignore
    ~on_certified:(fun bounds->certificates:=bounds)
    ~on_result:(fun id n->published:=(id,n)::!published) net reduction
    ["target",[name target];"unbounded",["emitted"]] in
  assert (!certificates=["target",Z.one] && !published=["target",Z.one]);
  let maximum,path=List.assoc "target" results in
  assert (List.length path=target);
  let marking=List.fold_left(fun marking (id,count)->
    assert (Z.equal count Z.one);
    Petri.fire (Petri.transition net id) marking)(Petri.initial net)path in
  assert (Z.equal marking.(target) maximum);
  print_endline "Targeted certificates enable witnesses beyond the general reduction pass"

let () =
  let places=Array.mapi(fun p id->Petri.{id;initial=Z.of_int(Bool.to_int(p=0))})
    [|"choice";"left";"right";"first";"second";"unbounded"|] in
  let transition id pre post =
    let unit=List.map(fun p->p,Z.one) in
    Petri.Arcs.transition id (unit pre) (unit post) in
  let transitions=[|
    Petri.Arcs.transition "choose_left" [0,Z.one] [1,Z.one;3,Z.of_int 2;4,Z.one];
    transition "choose_right" [0] [2];
    transition "grow_first" [1;2] [1;2;3];
    transition "grow_second" [1;2] [1;2;4];
    transition "always_grow" [] [5]|] in
  let net=Petri.{places;transitions;metadata=[]} in
  let reduction=Reduction.analyze net Config.defaults in
  let certified=ref [] and excluded=ref [] in
  let results=Explicit.upper_bound_witnesses ~check:ignore ~on_result:(fun _ _->())
    ~on_certified:(fun bounds->certified:=bounds)
    ~on_excluded:(fun id n->excluded:=(id,n)::!excluded) net reduction
    ["first",["first"];"second",["second"];"unbounded",["unbounded"]] in
  assert (!certified=[]);
  assert (List.sort compare !excluded=["first",Z.of_int 3;"second",Z.of_int 2]);
  let path=["choose_left",Z.one] in
  assert (List.sort compare results=["first",(Z.of_int 2,path);"second",(Z.one,path)]);
  let parent=Domain.self () in
  let parallel_excluded=ref [] in
  let parallel=Explicit.upper_bound_witnesses ~workers:4 ~check:ignore
    ~on_result:(fun _ _->assert(Domain.self ()=parent))
    ~on_certified:(fun _->assert(Domain.self ()=parent))
    ~on_excluded:(fun id n->assert(Domain.self ()=parent);parallel_excluded:=(id,n)::!parallel_excluded)
    net reduction ["first",["first"];"second",["second"];"unbounded",["unbounded"]] in
  assert(List.sort compare parallel=List.sort compare results);
  assert(List.sort compare !parallel_excluded=List.sort compare !excluded);
  assert(Explicit.direct_safety_or_quasi ~timeout:60. ~check:ignore net reduction ~one_safe:true
    = Some(false,Some("first",["choose_left"])));
  assert(Explicit.direct_safety_or_quasi ~workers:4 ~timeout:60. ~check:ignore net reduction ~one_safe:true
    = Some(false,Some("first",["choose_left"])));
  (match Explicit.direct_safety_or_quasi ~timeout:60. ~check:ignore net reduction ~one_safe:false with
   | Some(false,Some(("grow_first"|"grow_second"),[]))->()
   | _->assert false);
  print_endline "Backward closure proves exact maxima without a structural bound"
