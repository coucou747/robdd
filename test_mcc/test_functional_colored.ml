open Lib_mcc
open Colored_pnml
open Model

let () =
  let bit={name="bit";size=2;domain=Enumeration true} in
  let pair={name="pair";size=4;domain=Product[|bit;bit|]} in
  let constant n={sort=bit;value=Constant n} in
  let variable n={sort=bit;value=Variable n} in
  let tuple key value={sort=pair;value=Tuple[|constant key;value|]} in
  let arc key value={place=0;inscription=Number(Z.one,tuple key value)} in
  let x=variable 0 and y=variable 1 in
  let place={id="state";sort=pair;initial=Int_map.of_list[0,Z.one;2,Z.one]} in
  let rotate={id="rotate";inputs=[arc 0 x;arc 1 x];
    outputs=[arc 0 {sort=bit;value=Shift(x,1)};arc 1 x];
    guard=True;variables=[0]} in
  let copy={id="copy";inputs=[arc 1 x;arc 0 y];outputs=[arc 1 y;arc 0 y];
    guard=Compare(Ne,x,y);variables=[0;1]} in
  let model={places=[|place|];events=[|rotate;copy|];variables=[|bit;bit|]} in
  let check ()=() in
  let coordinates=Simulation.functional_coordinates ~check model in
  assert(coordinates=[0,0]);
  let expected=Simulation.state_space ~check ~memory:(64*1024*1024) ~progress:ignore model in
  let actual=Simulation.functional_state_space ~check ~memory:(64*1024*1024)
      ~progress:ignore model coordinates in
  assert(expected=(4,0));
  assert(actual=expected);
  let path=Filename.temp_file "functional-colored" ".pnml" in
  let parallel=Filename.temp_file "functional-colored-parallel" ".pnml" in
  Fun.protect ~finally:(fun()->Sys.remove path;Sys.remove parallel)(fun()->
    Out_channel.with_open_bin path (Unfold.write ~check ~max_bytes:65536 model);
    Out_channel.with_open_bin parallel (Unfold.write ~workers:4 ~check ~max_bytes:65536 model);
    assert(In_channel.with_open_bin path In_channel.input_all =
      In_channel.with_open_bin parallel In_channel.input_all);
    (match Out_channel.with_open_bin parallel (Unfold.write ~workers:4 ~check ~max_bytes:512 model) with
     | exception Unfold.Output_limit _->()
     | ()->assert false);
    let unfolded=Pnml.parse path in
    let graph=Explicit.explore ~bound:Z.one unfolded in
    let deadlocks=Array.fold_left(fun n edges->if edges=[] then n+1 else n)0 graph.edges in
    assert(actual=(Array.length graph.states,deadlocks)))

let () =
  let sort={name="wide";size=128;domain=Enumeration true} in
  let place={id="out";sort;initial=Int_map.empty} in
  let event={id="produce";inputs=[];guard=True;variables=[0];
    outputs=[{place=0;inscription=Number(Z.one,{sort;value=Variable 0})}]} in
  let model={places=[|place|];events=[|event|];variables=[|sort|]} in
  let serial=Filename.temp_file "wide-colored-serial" ".pnml" in
  let parallel=Filename.temp_file "wide-colored-parallel" ".pnml" in
  Fun.protect ~finally:(fun()->Sys.remove serial;Sys.remove parallel)(fun()->
    let parent=Domain.self () and parallel_check=Atomic.make false in
    let check ()=if Domain.self ()<>parent then Atomic.set parallel_check true in
    Out_channel.with_open_bin serial (Unfold.write ~workers:1 ~check ~max_bytes:262144 model);
    Out_channel.with_open_bin parallel (Unfold.write ~workers:4 ~check ~max_bytes:262144 model);
    let load path=In_channel.with_open_bin path In_channel.input_all in
    assert(load serial=load parallel);
    assert(Array.length (Pnml.parse parallel).Petri.transitions=128);
    if Domain.recommended_domain_count ()>1 then assert(Atomic.get parallel_check))
