type result = { values : (int * Z.t) list; disabled_transitions : int list }

let find ?(check=ignore) (net : Net.t) =
  let changed=Array.make (Array.length net.places) false in
  Array.iter(fun (tr:Net.transition)->
    check();List.iter(fun (p,_)->changed.(p)<-true)tr.delta)net.transitions;
  let values=ref [] in
  Array.iteri(fun p (place:Net.place)->
    check();if not changed.(p) then values:=(p,place.initial)::!values)net.places;
  let disabled_transitions=ref [] in
  Array.iteri(fun t (tr:Net.transition)->
    check();
    if List.exists(fun (p,n)->not changed.(p) && Z.gt n net.places.(p).initial)tr.pre then
      disabled_transitions:=t::!disabled_transitions)net.transitions;
  {values=List.rev !values;disabled_transitions=List.rev !disabled_transitions}
