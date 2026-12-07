open Colored_pnml

let () =
  let path="data_mcc/corpus/2026/TokenRing-COL-005/TokenRing-COL-005/model.pnml" in
  let check ()=() in
  let model=Lib_mcc.Colored_input.load ~check path in
  let coordinates=Simulation.functional_coordinates ~check model in
  assert(Lib_mcc.Colored_functional_symbolic.eligible model coordinates);
  let explicit=Simulation.functional_state_space ~check
      ~memory:(256*1024*1024) ~progress:ignore model coordinates in
  let symbolic=Lib_mcc.Colored_functional_symbolic.state_space ~check
      ~memory:(256*1024*1024) ~progress:ignore model coordinates in
  match symbolic with
  | Some(count,_,_)->assert(Z.equal count (Z.of_int(fst explicit)))
  | None->assert false
