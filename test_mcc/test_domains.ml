open Lib_mcc

let () =
  let jobs=128 in
  let parent=Domain.self () in
  let seen=Array.init jobs (fun _->Atomic.make 0) in
  let results=Mcc_domains.init ~workers:4 jobs (fun i->
    Atomic.incr seen.(i);
    i*i,Domain.self ()) in
  Array.iteri(fun i (square,_)->assert(square=i*i && Atomic.get seen.(i)=1))results;
  assert(snd results.(0)=parent);
  if Mcc_domains.count ~workers:4 ~jobs>1 then begin
    assert(Array.exists(fun (_,domain)->domain<>parent)results);
    Mcc_domains.iter ~workers:4 jobs (fun _->
      assert(Mcc_domains.count ~workers:4 ~jobs=1))
  end;
  let active=Atomic.make 0 in
  let exception Probe_failure in
  (match Mcc_domains.iter ~workers:4 jobs (fun i->
     Atomic.incr active;
     Fun.protect ~finally:(fun()->Atomic.decr active)(fun()->
       if i=0 then raise Probe_failure else Domain.cpu_relax ())) with
   | exception Probe_failure->assert(Atomic.get active=0)
   | ()->assert false);
  assert(Mcc_domains.init ~workers:4 4 succ=[|1;2;3;4|])

let () =
  let places=Array.init 3 (fun p->
    Petri.{id="p"^string_of_int p;initial=Z.of_int(Bool.to_int(p=0))}) in
  let transitions=Array.init 4100 (fun i->
    let source=i mod 3 in
    Petri.Arcs.transition ("move_"^string_of_int i) [source,Z.one] [(source+1) mod 3,Z.one]) in
  let net=Petri.{places;transitions;metadata=[]} in
  let serial={Config.defaults with workers=1} in
  let parallel={serial with workers=4} in
  let r1=Reduction.analyze net serial and r4=Reduction.analyze net parallel in
  assert(Reduction.to_json net r1=Reduction.to_json net r4);
  assert(Reduction.transition_representative r1=Reduction.transition_representative r4);
  assert(Layout.make net serial r1=Layout.make net parallel r4);
  let stop=Petri.Arcs.transition "stop" [0,Z.one] [] in
  let net={net with transitions=[|stop|]} in
  let walk workers=Explicit.find_deadlock ~workers ~check:ignore ~samples:8 ~steps:2 net in
  assert(walk 1=walk 4);
  match walk 4 with
  | Some(["stop"],[_;final])->assert(Array.for_all (Z.equal Z.zero) final)
  | _->assert false

let () =
  let places=Array.init 8 (fun p->
    Petri.{id="place_"^string_of_int p;initial=Z.of_int(Bool.to_int(p mod 2=0))}) in
  let transitions=Array.init 8 (fun p->
    let target=if p mod 2=0 then p+1 else p-1 in
    Petri.Arcs.transition ("step_"^string_of_int p) [p,Z.one] [target,Z.one]) in
  let net=Petri.{places;transitions;metadata=[]} in
  let reduction=Reduction.analyze net Config.defaults in
  let check workers timeout=
    Explicit.direct_safety_or_quasi ~workers ~timeout ~check:ignore net reduction ~one_safe:false in
  assert(check 1 30.=Some(true,None));
  assert(check 4 30.=check 1 30.);
  assert(check 4 0.=None)
