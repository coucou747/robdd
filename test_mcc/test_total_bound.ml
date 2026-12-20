open Lib_mcc
let () =
  let z=Z.of_int in
  let single pre post={Petri.places=[|{id="p";initial=z 3}|];
    transitions=[|Petri.Arcs.transition "step" [0,z pre] [0,z post]|];metadata=[]} in
  let drain=single 1 0 and blocked_growth=single 4 5 in
  let reduction=Reduction.analyze drain Config.defaults in
  assert(Reduction.attained_initial_total drain reduction=Some(z 3));
  let floor=Reduction.analyze blocked_growth Config.defaults in
  assert(Reduction.bounds floor=[|z 3|]);
  assert((Reduction.initial_floor floor).(0));
  assert(Reduction.attained_initial_total blocked_growth floor=None);
  let transfer={Petri.places=[|{id="p";initial=z 3};{id="q";initial=Z.zero}|];
    transitions=[|Petri.Arcs.transition "move" [0,Z.one] [1,Z.one]|];metadata=[]} in
  assert(Reduction.attained_initial_total transfer (Reduction.analyze transfer Config.defaults)=None);
  assert(Reduction.attained_initial_total transfer
    (Reduction.analyze ~marking_certificates:true transfer Config.defaults)=Some(z 3));
  let pairs=257 in
  let independent=Petri.{places=Array.init(2*pairs)(fun i->{id=string_of_int i;initial=if i<pairs then Z.one else Z.zero});
    transitions=Array.init pairs(fun i->Arcs.transition(string_of_int i)[i,Z.one][i+pairs,Z.one]);metadata=[]} in
  let reduction=Reduction.analyze ~marking_certificates:true independent Config.defaults in
  assert(Reduction.attained_initial_total independent reduction=Some(z pairs));
  let exception Cancel in
  (match Reduction.attained_initial_total ~check:(fun()->raise Cancel) independent reduction with
   | _->assert false | exception Cancel->());
  let grow={Petri.places=[|{id="p";initial=z 3};{id="fuel";initial=Z.one}|];
    transitions=[|Petri.Arcs.transition "grow" [1,Z.one] [0,z 2]|];metadata=[]} in
  assert(Reduction.attained_initial_total grow (Reduction.analyze grow Config.defaults)=None);
  let path=Filename.temp_file "total-bound" ".pnml" in
  Fun.protect ~finally:(fun()->Sys.remove path)(fun()->
    Out_channel.with_open_text path(fun ch->output_string ch
      "<pnml><net id='n' type='http://www.pnml.org/version-2009/grammar/ptnet'><page id='p'>\
       <place id='stock'><initialMarking><text>3</text></initialMarking></place>\
       <place id='fuel'><initialMarking><text>1</text></initialMarking></place>\
       <transition id='grow'/><arc id='a' source='fuel' target='grow'/>\
       <arc id='b' source='grow' target='stock'><inscription><text>2</text></inscription></arc>\
       </page></net></pnml>");
    let result=Solver.run_pt path {Config.defaults with workers=1;requests_ast=false;diagnostics=true} in
    let open Yojson.Safe.Util in
    assert(member "states" result=`String "2");
    assert(member "max_token_per_marking" result=`String "5");
    assert(member "max_token_in_place" result=`String "5"))

let () =
  (* Closed form for two blocks, independent of automatic engine selection. *)
  let n=Z.pow (Z.of_int 10) 100 in
  let choose3 n=Z.divexact (Z.mul n (Z.mul (Z.pred n) (Z.sub n (Z.of_int 2)))) (Z.of_int 6) in
  let all=Z.add (choose3 (Z.add n (Z.of_int 3)))
    (Z.add (Z.mul (Z.of_int 2) (choose3 (Z.add n (Z.of_int 2)))) (choose3 (Z.succ n))) in
  let expected=Z.sub all (Z.add (Z.succ n) (Z.add (Z.of_int 2) (Z.mul (Z.of_int 2) n))) in
  let states,deadlocks=Paired_transfer_ring.count ~check:ignore {blocks=2;pairs=n} in
  assert(Z.equal states expected && Z.equal deadlocks Z.zero)
