type t = {
  delta : Net.arcs array;
  incoming : Net.arcs array;
  outgoing : Net.arcs array;
}

let make (net : Net.t) =
  Net.validate net;
  let places=Array.length net.places in
  let incoming=Array.make places [] and outgoing=Array.make places [] in
  for t=Array.length net.transitions-1 downto 0 do
    let tr=net.transitions.(t) in
    List.iter(fun (p,n)->outgoing.(p)<-(t,n)::outgoing.(p))tr.pre;
    List.iter(fun (p,n)->incoming.(p)<-(t,n)::incoming.(p))tr.post
  done;
  {delta=Array.map(fun (tr:Net.transition)->tr.delta)net.transitions;incoming;outgoing}
