open Colored_pnml
open Model

let ring n =
  let color={name="color";size=n;domain=Enumeration true} in
  let pair={name="pair";size=n*n;domain=Product[|color;color|]} in
  let constant i={sort=color;value=Constant i} in
  let variable i={sort=color;value=Variable i} in
  let key=variable 0 and x=variable 1 and y=variable 2 in
  let previous={sort=color;value=Shift(key,-1)} in
  let arc key payload={place=0;inscription=Number(Z.one,
    {sort=pair;value=Tuple[|key;payload|]})} in
  let copy={id="copy";variables=[0;1;2];
    inputs=[arc key x;arc previous y];outputs=[arc key y;arc previous y];
    guard=And[Compare(Ne,key,constant 0);Compare(Ne,x,y)]} in
  let gate={id="gate";variables=[1];guard=True;
    inputs=[arc (constant 0) x;arc (constant(n-1)) x];
    outputs=[arc (constant 0) {sort=color;value=Shift(x,1)};arc (constant(n-1)) x]} in
  {places=[|{id="state";sort=pair;
     initial=Int_map.of_list(List.init n(fun i->i*n,Z.one))}|];
   events=[|copy;gate|];variables=[|color;color;color|]}

let () =
  List.iter(fun n->
    let check ()=() and model=ring n in
    let coordinates=Simulation.functional_coordinates ~check model in
    assert(Lib_mcc.Colored_functional_symbolic.eligible model coordinates);
    let explicit=Simulation.functional_state_space ~check
      ~memory:(256*1024*1024) ~progress:ignore model coordinates in
    match Lib_mcc.Colored_functional_symbolic.state_space ~check
      ~memory:(256*1024*1024) ~progress:ignore model coordinates with
    | Some(count,_,_)->assert(Z.equal count (Z.of_int(fst explicit)))
    | None->assert false)[3;4]
