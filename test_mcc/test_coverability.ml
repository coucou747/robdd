open Lib_mcc

let place id initial : Petri.place = {id;initial=Z.of_int initial}
let transition id pre post =
  Petri.Arcs.transition id
    (List.map(fun(i,n)->i,Z.of_int n)pre)
    (List.map(fun(i,n)->i,Z.of_int n)post)

let () =
  let bounded={Petri.places=[|place "p" 1;place "q" 0|];
    transitions=[|transition "go" [0,1] [1,1];transition "back" [1,1] [0,1]|];metadata=[]} in
  let result=Coverability.analyze ~check:ignore bounded in
  assert(result.maxima=[|Some Z.one;Some Z.one|]);
  assert(result.fireable=[|true;true|]);
  assert(Coverability.maximum_sum result [0;1]=Some(Z.of_int 1));
  let unbounded={Petri.places=[|place "p" 0|];
    transitions=[|transition "produce" [] [0,1]|];metadata=[]} in
  let result=Coverability.analyze ~check:ignore unbounded in
  assert(result.maxima=[|None|]);
  assert(result.fireable=[|true|]);
  assert(Coverability.maximum_sum result [0]=None);
  assert(List.exists(fun marking->marking=[|None|])result.markings);
  let model=Filename.temp_file "unbounded" ".pnml" in
  Fun.protect ~finally:(fun()->Sys.remove model)(fun()->
    let channel=open_out model in
    output_string channel
      "<pnml xmlns='http://www.pnml.org/version-2009/grammar/pnml'><net id='n' type='http://www.pnml.org/version-2009/grammar/ptnet'><page id='page'><place id='p'/><transition id='produce'/><arc id='a' source='produce' target='p'/></page></net></pnml>";
    close_out channel;
    let config={Config.defaults with workers=1;timeout=10.} in
    let state=Solver.run_pt model config in
    assert(Yojson.Safe.Util.member "state_space_finite" state=`Bool false);
    assert(Yojson.Safe.Util.member "states" state=`Null);
    let safe=Solver.run_pt model {config with exam="OneSafe"} in
    assert(Yojson.Safe.Util.member "verdicts" safe |> Yojson.Safe.Util.member "OneSafe" = `Bool false);
    let live=Solver.run_pt model {config with exam="QuasiLiveness"} in
    assert(Yojson.Safe.Util.member "verdicts" live |> Yojson.Safe.Util.member "QuasiLiveness" = `Bool true);
    let properties=Filename.temp_file "unbounded-bound" ".xml" in
    Fun.protect ~finally:(fun()->Sys.remove properties)(fun()->
      let channel=open_out properties in
      output_string channel "<property-set><property><id>p-bound</id><formula><place-bound><place>p</place></place-bound></formula></property></property-set>";
      close_out channel;
      let bounds=Solver.run_pt ~properties model {config with exam="UpperBounds"} in
      assert(Yojson.Safe.Util.member "unbounded_bounds" bounds=`List[`String "p-bound"])
    ));
  print_endline "Karp-Miller coverability detects bounded and unbounded places"
